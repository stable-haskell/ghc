// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import ghcjvm.rts.VecCarrier.Kind;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.HashMap;
import java.util.Map;

/**
 * RTS checks for the SIMD struct helpers (Goal 0024 SIMD-S1 STRUCT
 * slice): per-kind roundtrips of {@link VecStructOps} broadcast, pack,
 * lane read, insert, and shuffle over Main's frozen raw-long {@link
 * VecCarrier}, including the 64-lane edges, truncation edges, exact-kind
 * negatives, out-of-range negatives, factory shape refusals, and
 * input/result isolation.
 *
 * <p>The lane oracle is independent of the implementation: integer
 * canonical forms come from Java narrowing casts ({@code (byte)},
 * {@code (short)}, {@code (int)} + widening), float canonical forms from
 * a direct 32-bit mask / 64-bit identity on the raw bits, never from
 * {@code VecCarrier.canonical} or the {@code VecStructOps} under test.
 * Floating lanes are asserted as EXACT long bits (NaN payloads,
 * signaling NaNs, both zeros), never by classification. Narrow float
 * shapes rotate the 16-entry corpus window per template so every entry
 * is observed through pack, lane read, insert, and shuffle at every
 * width. Shuffle additionally replays the pinned GHC executable {@code
 * testsuite/tests/simd/should_run/int64x2_shuffle} rows ({@code a=[0,11]},
 * {@code b=[22,33]}, all 16 index pairs).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.VecStructCheck}.
 */
public final class VecStructCheck {
  private VecStructCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static void expectMsg(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)
          && failure.getMessage() != null
          && failure.getMessage().contains(cause)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  /**
   * Independent canonical form: integer lanes via Java narrowing casts
   * (not the helper under test); float lanes via a direct raw-bit mask
   * (F32: low 32 bits) or identity (F64). No float/double conversion.
   */
  static long canonRaw(Kind kind, long v) {
    if (kind.isFloat) {
      return kind.elemBits == 32 ? v & 0xFFFF_FFFFL : v;
    }
    return switch (kind.elemBits) {
      case 8 -> kind.signed ? (byte) v : ((byte) v) & 0xFFL;
      case 16 -> kind.signed ? (short) v : ((short) v) & 0xFFFFL;
      case 32 -> kind.signed ? (int) v : ((int) v) & 0xFFFF_FFFFL;
      default -> v;
    };
  }

  static long[] pattern(Kind kind) {
    long[] out = new long[kind.lanes];
    for (int i = 0; i < out.length; i++) {
      out[i] = i * 7L + 3;
    }
    // Edges at the widest lanes every kind shares.
    out[0] = -1L;
    out[out.length - 1] = 0x123456789ABCDEF0L;
    if (out.length > 2) {
      out[1] = Long.MIN_VALUE;
      out[out.length - 2] = Long.MAX_VALUE;
    }
    return out;
  }

  /**
   * Raw-bit floating corpus: positive/negative quiet NaNs (canonical +
   * payloads), positive/negative signaling NaNs, multiple payloads, both
   * zeros, both infinities, finite values, subnormal-min and max-finite.
   * F32 entries are zero-extended binary32; F32_HIGH pins high-bit masking.
   */
  static final long[] CORPUS_F32 = {
    0x7FC00000L, 0xFFC00000L, 0x7FC00001L, 0xFFC12345L,
    0x7FA00000L, 0xFFA00001L, 0x7FC0BEEFL, 0x7FFFFFFFL,
    0x00000000L, 0x80000000L, 0x7F800000L, 0xFF800000L,
    0x3FC00000L, 0xC0200000L, 0x00000001L, 0x7F7FFFFFL,
  };
  static final long F32_HIGH = 0xDEAD_BEEFL << 32 | 0x7FC00001L;

  static final long[] CORPUS_F64 = {
    0x7FF8000000000000L, 0xFFF8000000000000L,
    0x7FF8000000000001L, 0xFFF8000000001234L,
    0x7FF4000000000000L, 0xFFF4000000000001L,
    0x7FF80000DEADBEEFL, 0x7FFFFFFFFFFFFFFFL,
    0x0000000000000000L, 0x8000000000000000L,
    0x7FF0000000000000L, 0xFFF0000000000000L,
    0x3FF8000000000000L, 0xC004000000000000L,
    0x0000000000000001L, 0x7FEFFFFFFFFFFFFFL,
  };

  static long[] corpus(Kind kind) {
    return kind.elemBits == 32 ? CORPUS_F32 : CORPUS_F64;
  }

  static long[] patternBits(Kind kind) {
    long[] edge = corpus(kind);
    long[] out = new long[kind.lanes];
    for (int i = 0; i < out.length; i++) {
      out[i] = edge[i % edge.length];
    }
    // High-bit masking edge on F32 (masked by canonicalization).
    if (kind.elemBits == 32 && out.length > 3) {
      out[3] = F32_HIGH;
    }
    return out;
  }

  /** Position-weighted sum: lane permutations are visible (unlike a plain sum). */
  static long weighted(long[] canon) {
    long acc = 0;
    for (int i = 0; i < canon.length; i++) {
      acc += canon[i] * (i + 1L);
    }
    return acc;
  }

  /** Raw-bit XOR fold over exact lane bits. */
  static long xorFold(long[] canon) {
    long acc = 0;
    for (long v : canon) {
      acc ^= v;
    }
    return acc;
  }

  private static long[] canonAll(Kind kind, long[] raw) {
    long[] out = new long[raw.length];
    for (int i = 0; i < out.length; i++) {
      out[i] = canonRaw(kind, raw[i]);
    }
    return out;
  }

  private static long[] lanesOf(Kind kind, VecCarrier c) {
    long[] out = new long[kind.lanes];
    for (int i = 0; i < out.length; i++) {
      out[i] = VecStructOps.lane(kind, c, i);
    }
    return out;
  }

  private record KindWant(int lanes, int elemBits, boolean signed, boolean isFloat) {}

  /** Kind metadata by enum NAME (never ordinal: Main's declaration order differs). */
  private static void kindTable() {
    Map<String, KindWant> want = new HashMap<>();
    want.put("I8x16", new KindWant(16, 8, true, false));
    want.put("I8x32", new KindWant(32, 8, true, false));
    want.put("I8x64", new KindWant(64, 8, true, false));
    want.put("I16x8", new KindWant(8, 16, true, false));
    want.put("I16x16", new KindWant(16, 16, true, false));
    want.put("I16x32", new KindWant(32, 16, true, false));
    want.put("I32x4", new KindWant(4, 32, true, false));
    want.put("I32x8", new KindWant(8, 32, true, false));
    want.put("I32x16", new KindWant(16, 32, true, false));
    want.put("I64x2", new KindWant(2, 64, true, false));
    want.put("I64x4", new KindWant(4, 64, true, false));
    want.put("I64x8", new KindWant(8, 64, true, false));
    want.put("W8x16", new KindWant(16, 8, false, false));
    want.put("W8x32", new KindWant(32, 8, false, false));
    want.put("W8x64", new KindWant(64, 8, false, false));
    want.put("W16x8", new KindWant(8, 16, false, false));
    want.put("W16x16", new KindWant(16, 16, false, false));
    want.put("W16x32", new KindWant(32, 16, false, false));
    want.put("W32x4", new KindWant(4, 32, false, false));
    want.put("W32x8", new KindWant(8, 32, false, false));
    want.put("W32x16", new KindWant(16, 32, false, false));
    want.put("W64x2", new KindWant(2, 64, false, false));
    want.put("W64x4", new KindWant(4, 64, false, false));
    want.put("W64x8", new KindWant(8, 64, false, false));
    // Main marks float kinds signed=false (frozen metadata convention).
    want.put("F32x4", new KindWant(4, 32, false, true));
    want.put("F32x8", new KindWant(8, 32, false, true));
    want.put("F32x16", new KindWant(16, 32, false, true));
    want.put("F64x2", new KindWant(2, 64, false, true));
    want.put("F64x4", new KindWant(4, 64, false, true));
    want.put("F64x8", new KindWant(8, 64, false, true));
    check("kinds-30", Kind.values().length == 30);
    for (Kind k : Kind.values()) {
      KindWant w = want.get(k.name());
      check("kind-" + k.name(), w != null && k.lanes == w.lanes() && k.elemBits == w.elemBits()
          && k.signed == w.signed() && k.isFloat == w.isFloat());
    }
  }

  /** Broadcast scalars: integer truncators, or the raw-bit NaN corpus for float kinds. */
  static long[] scalars(Kind kind) {
    if (kind.isFloat) {
      long[] edge = corpus(kind);
      long[] out = new long[edge.length + (kind.elemBits == 32 ? 1 : 0)];
      System.arraycopy(edge, 0, out, 0, edge.length);
      if (kind.elemBits == 32) {
        out[out.length - 1] = F32_HIGH;
      }
      return out;
    }
    return new long[] {
      0L, 1L, -1L, 0x7FL, 0x80L, 0xFFL, 0x100L, 0x1FFL, -0x100L,
      0x7FFFL, 0x8000L, 0xFFFFL, 0x10000L, 0x7FFFFFFFL, 0x80000000L, 0xFFFFFFFFL,
      0x100000000L, Long.MIN_VALUE, Long.MAX_VALUE, 0x123456789ABCDEF0L
    };
  }

  private static void oneKind(Kind kind) {
    String tag = kind.name();
    long[] truncators = scalars(kind);
    for (long v : truncators) {
      VecCarrier c = VecStructOps.broadcast(kind, v);
      long want = canonRaw(kind, v);
      if (c.kind() != kind) {
        throw new AssertionError(tag + " broadcast kind of " + v);
      }
      for (int i = 0; i < kind.lanes; i++) {
        if (VecStructOps.lane(kind, c, i) != want) {
          throw new AssertionError(tag + " broadcast of 0x" + Long.toHexString(v) + " lane " + i
              + " want 0x" + Long.toHexString(want));
        }
      }
    }
    check(tag + "-broadcast-x" + truncators.length, true);

    long[] lanes = kind.isFloat ? patternBits(kind) : pattern(kind);
    VecCarrier p = VecStructOps.pack(kind, lanes.clone());
    long[] want = canonAll(kind, lanes);
    boolean round = p.kind() == kind;
    long[] got = lanesOf(kind, p);
    for (int i = 0; i < kind.lanes && round; i++) {
      round = got[i] == want[i];
    }
    check(tag + "-pack-unpack-roundtrip", round);
    // Lane-specific/weighted/raw-bit observations over the roundtrip.
    check(tag + "-roundtrip-weighted", weighted(got) == weighted(want));
    check(tag + "-roundtrip-xor", xorFold(got) == xorFold(want));
    // Narrow float shapes see only the first N corpus entries above;
    // rotate the 16-entry window so signaling NaNs and both zeros pass
    // through pack/unpack at every width, compared lane-exact.
    if (kind.isFloat) {
      long[] edge = corpus(kind);
      int rotations = (edge.length + kind.lanes - 1) / kind.lanes;
      for (int r = 1; r < rotations; r++) {
        long[] rl = new long[kind.lanes];
        for (int i = 0; i < rl.length; i++) {
          rl[i] = edge[(r * kind.lanes + i) % edge.length];
        }
        VecCarrier rp = VecStructOps.pack(kind, rl.clone());
        long[] rw = canonAll(kind, rl);
        long[] rg = lanesOf(kind, rp);
        for (int i = 0; i < kind.lanes; i++) {
          if (rp.kind() != kind || rg[i] != rw[i]) {
            throw new AssertionError(tag + " rotated pack/unpack r" + r + " lane " + i
                + " got 0x" + Long.toHexString(rg[i]) + " want 0x" + Long.toHexString(rw[i]));
          }
        }
        if (weighted(rg) != weighted(rw) || xorFold(rg) != xorFold(rw)) {
          throw new AssertionError(tag + " rotated pack/unpack r" + r + " observations");
        }
      }
      if (rotations > 1) {
        check(tag + "-pack-unpack-rotated-x" + (rotations - 1), true);
      }
    }

    // Insert at first/middle/last lanes; source unchanged. Float kinds
    // rotate the base window per spot and cycle every corpus entry as the
    // replacement value, so signaling NaNs and both zeros are observed
    // through insert at every width, compared lane-exact.
    int[] spots = {0, kind.lanes - 1, kind.lanes / 2};
    if (kind.isFloat) {
      long[] edge = corpus(kind);
      for (int s = 0; s < spots.length; s++) {
        int spot = spots[s];
        long[] fbase = new long[kind.lanes];
        for (int i = 0; i < fbase.length; i++) {
          fbase[i] = edge[(s * 5 + i) % edge.length];
        }
        if (s == 0 && kind.elemBits == 32 && fbase.length > 3) {
          fbase[3] = F32_HIGH;
        }
        VecCarrier fp = VecStructOps.pack(kind, fbase.clone());
        long[] fwant = canonAll(kind, fbase);
        for (int c = 0; c < edge.length; c++) {
          long scalar = edge[c];
          VecCarrier q = VecStructOps.insert(kind, fp, scalar, spot);
          long w = canonRaw(kind, scalar);
          boolean okIns = q.kind() == kind && q != fp && VecStructOps.lane(kind, q, spot) == w;
          for (int i = 0; i < kind.lanes && okIns; i++) {
            if (i != spot) {
              okIns = VecStructOps.lane(kind, q, i) == VecStructOps.lane(kind, fp, i);
            }
          }
          // Source carrier unchanged (input isolation).
          for (int i = 0; i < kind.lanes && okIns; i++) {
            okIns = VecStructOps.lane(kind, fp, i) == fwant[i];
          }
          if (!okIns) {
            throw new AssertionError(tag + " insert at " + spot + " corpus " + c);
          }
        }
      }
      check(tag + "-insert-x48-isolated", true);
    } else {
      long[] insertScalars = new long[] {0x1FFL, -1L, 0x123456789ABCDEF0L};
      for (int s = 0; s < spots.length; s++) {
        int spot = spots[s];
        long scalar = insertScalars[s];
        VecCarrier q = VecStructOps.insert(kind, p, scalar, spot);
        long w = canonRaw(kind, scalar);
        boolean okIns = q.kind() == kind && q != p && VecStructOps.lane(kind, q, spot) == w;
        for (int i = 0; i < kind.lanes && okIns; i++) {
          if (i != spot) {
            okIns = VecStructOps.lane(kind, q, i) == VecStructOps.lane(kind, p, i);
          }
        }
        // Source carrier unchanged (input isolation).
        for (int i = 0; i < kind.lanes && okIns; i++) {
          okIns = VecStructOps.lane(kind, p, i) == want[i];
        }
        if (!okIns) {
          throw new AssertionError(tag + " insert at " + spot);
        }
      }
      check(tag + "-insert-x3-isolated", true);
    }

    // Shuffle: identity, reverse, all-from-y, interleave. Float kinds
    // rotate the x/y corpus windows so every entry (signaling NaNs, both
    // zeros) is observed through shuffle at every width, lane-exact.
    int n = kind.lanes;
    int rotations = kind.isFloat ? (corpus(kind).length + n - 1) / n : 1;
    for (int r = 0; r < rotations; r++) {
      long[] xl = new long[n];
      long[] yl = new long[n];
      if (kind.isFloat) {
        long[] edge = corpus(kind);
        for (int i = 0; i < n; i++) {
          xl[i] = edge[(r * n + i) % edge.length];
          yl[i] = edge[(r * n + 5 + i) % edge.length];
        }
      } else {
        for (int i = 0; i < n; i++) {
          xl[i] = 1000 + i;
          yl[i] = 2000 + i;
        }
      }
      VecCarrier x = VecStructOps.pack(kind, xl);
      VecCarrier y = VecStructOps.pack(kind, yl);
      long[] xc = canonAll(kind, xl);
      long[] yc = canonAll(kind, yl);
      int[][] masks = new int[4][n];
      for (int i = 0; i < n; i++) {
        masks[0][i] = i;
        masks[1][i] = n - 1 - i;
        masks[2][i] = n + i;
        masks[3][i] = (i % 2 == 0) ? i / 2 : n + (n - 1 - i / 2);
      }
      String[] mnames = {"identity", "reverse", "all-y", "interleave"};
      for (int m = 0; m < 4; m++) {
        VecCarrier s = VecStructOps.shuffle(kind, x, y, masks[m].clone());
        boolean okSh = s.kind() == kind && s != x && s != y;
        long[] sg = new long[n];
        for (int i = 0; i < n && okSh; i++) {
          int sel = masks[m][i];
          long w = sel < n ? xc[sel] : yc[sel - n];
          sg[i] = VecStructOps.lane(kind, s, i);
          okSh = sg[i] == w;
        }
        if (!okSh) {
          throw new AssertionError(tag + " shuffle r" + r + " " + mnames[m]);
        }
        long[] sw = new long[n];
        for (int i = 0; i < n; i++) {
          int sel = masks[m][i];
          sw[i] = sel < n ? xc[sel] : yc[sel - n];
        }
        if (weighted(sg) != weighted(sw) || xorFold(sg) != xorFold(sw)) {
          throw new AssertionError(tag + " shuffle r" + r + " " + mnames[m] + " observations");
        }
      }
      if (r == 0) {
        check(tag + "-shuffle-x4", true);
        // Inputs unchanged by shuffle.
        boolean stable = true;
        for (int i = 0; i < n && stable; i++) {
          stable = VecStructOps.lane(kind, x, i) == xc[i] && VecStructOps.lane(kind, y, i) == yc[i];
        }
        check(tag + "-shuffle-inputs-stable", stable);
      }
    }
    if (rotations > 1) {
      check(tag + "-shuffle-rotated-x" + (rotations - 1), true);
    }

    // Caller array not retained (input isolation).
    long[] retained = lanes.clone();
    VecCarrier r = VecStructOps.pack(kind, retained);
    retained[0] = 0x5555555555555555L;
    for (int i = 1; i < retained.length; i++) {
      retained[i] = ~retained[i];
    }
    boolean copies = r != p;
    for (int i = 0; i < n && copies; i++) {
      copies = VecStructOps.lane(kind, r, i) == want[i];
    }
    check(tag + "-pack-copies", copies);

    // Result array isolated: mutating lanes() output changes nothing.
    long[] peek = r.lanes();
    for (int i = 0; i < peek.length; i++) {
      peek[i] = 0xAAAAAAAAAAAAAAAAL ^ i;
    }
    boolean resIso = true;
    for (int i = 0; i < n && resIso; i++) {
      resIso = VecStructOps.lane(kind, r, i) == want[i];
    }
    check(tag + "-result-isolated", resIso);
  }

  /** Replays the pinned GHC executable shuffle rows (int64x2_shuffle). */
  private static void ghcShuffleRows() {
    Kind k = Kind.I64x2;
    VecCarrier a = VecStructOps.pack(k, new long[] {0, 11});
    VecCarrier b = VecStructOps.pack(k, new long[] {22, 33});
    long[] concat = {0, 11, 22, 33};
    for (int p = 0; p < 4; p++) {
      for (int q = 0; q < 4; q++) {
        VecCarrier s = VecStructOps.shuffle(k, a, b, new int[] {p, q});
        long x0 = VecStructOps.lane(k, s, 0);
        long x1 = VecStructOps.lane(k, s, 1);
        if (x0 != concat[p] || x1 != concat[q]) {
          throw new AssertionError("ghc-shuffle (" + p + "," + q + ") = (" + x0 + "," + x1 + ")");
        }
      }
    }
    check("ghc-shuffle-int64x2-x16", true);
  }

  private static void negatives() {
    Kind k8 = Kind.I8x64;
    VecCarrier v = VecStructOps.broadcast(k8, 5);
    // Lane-index bounds follow the frozen carrier policy.
    expectMsg("neg-lane-hi", IndexOutOfBoundsException.class, "of 64",
        () -> VecStructOps.lane(k8, v, 64));
    expect("neg-lane-neg", IndexOutOfBoundsException.class, () -> VecStructOps.lane(k8, v, -1));
    expectMsg("neg-insert-hi", IndexOutOfBoundsException.class, "of 64",
        () -> VecStructOps.insert(k8, v, 1, 64));
    expect("neg-insert-neg", IndexOutOfBoundsException.class,
        () -> VecStructOps.insert(k8, v, 1, -1));
    expect("neg-insert-min", IndexOutOfBoundsException.class,
        () -> VecStructOps.insert(k8, v, 1, Integer.MIN_VALUE));
    expect("neg-insert-max", IndexOutOfBoundsException.class,
        () -> VecStructOps.insert(k8, v, 1, Integer.MAX_VALUE));
    Kind f = Kind.F32x4;
    VecCarrier fv = VecStructOps.broadcast(f, 0x3F800000L);
    expect("neg-laneF-hi", IndexOutOfBoundsException.class, () -> VecStructOps.lane(f, fv, 4));
    expect("neg-insertF-hi", IndexOutOfBoundsException.class,
        () -> VecStructOps.insert(f, fv, 0L, 4));
    expect("neg-insertF-neg", IndexOutOfBoundsException.class,
        () -> VecStructOps.insert(f, fv, 0L, -1));
    // Shuffle select out of range: recorded target-defined unchecked, fails closed.
    VecCarrier x = VecStructOps.broadcast(Kind.I32x4, 1);
    VecCarrier y = VecStructOps.broadcast(Kind.I32x4, 2);
    expectMsg("neg-shuffle-hi", IndexOutOfBoundsException.class, "out of range",
        () -> VecStructOps.shuffle(Kind.I32x4, x, y, new int[] {0, 1, 2, 8}));
    expect("neg-shuffle-neg", IndexOutOfBoundsException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x, y, new int[] {0, 1, 2, -1}));
    expect("neg-shuffle-min", IndexOutOfBoundsException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x, y, new int[] {0, 1, 2, Integer.MIN_VALUE}));
    expect("neg-shuffle-max", IndexOutOfBoundsException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x, y, new int[] {0, 1, 2, Integer.MAX_VALUE}));
    expect("neg-shuffle-short", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x, y, new int[] {0, 1, 2}));
    expect("neg-shuffle-long", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x, y, new int[] {0, 1, 2, 3, 4}));
    expect("neg-shuffle-null", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x, y, null));
    // Exact vec-kind/count mismatch: same count but wrong kind refuses.
    expect("neg-shuffle-kind-count", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x,
            VecStructOps.broadcast(Kind.I32x8, 2), new int[] {0, 1, 2, 3}));
    expect("neg-shuffle-kind-samecount", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x,
            VecStructOps.broadcast(Kind.W32x4, 2), new int[] {0, 1, 2, 3}));
    expect("neg-shuffle-kind-float", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x,
            VecStructOps.broadcast(Kind.F32x4, 0L), new int[] {0, 1, 2, 3}));
    expect("neg-shuffle-x-kind", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(Kind.W32x4, x, y, new int[] {0, 1, 2, 3}));
    // The finding-3 witness: an I8x16 carrier must not flow through a
    // W8x16 lane read (signed -1 versus canonical 255).
    VecCarrier i8 = VecStructOps.broadcast(Kind.I8x16, -1L);
    expectMsg("neg-lane-word8-int8-carrier", IllegalArgumentException.class, "W8x16",
        () -> VecStructOps.lane(Kind.W8x16, i8, 0));
    expect("neg-insert-word8-int8-carrier", IllegalArgumentException.class,
        () -> VecStructOps.insert(Kind.W8x16, i8, 0L, 0));
    expect("neg-lane-count", IllegalArgumentException.class,
        () -> VecStructOps.lane(Kind.I8x32, v, 0));
    expect("neg-insert-count", IllegalArgumentException.class,
        () -> VecStructOps.insert(Kind.I8x32, v, 0L, 0));
    expect("neg-lane-float-int", IllegalArgumentException.class,
        () -> VecStructOps.lane(Kind.F32x4, x, 0));
    expect("neg-lane-int-float", IllegalArgumentException.class,
        () -> VecStructOps.lane(Kind.I32x4, fv, 0));
    // Null refusals (expected kind, carriers, arrays).
    expect("neg-broadcast-null-kind", IllegalArgumentException.class,
        () -> VecStructOps.broadcast(null, 1L));
    expect("neg-pack-null-kind", IllegalArgumentException.class,
        () -> VecStructOps.pack(null, new long[2]));
    expect("neg-lane-null-kind", IllegalArgumentException.class,
        () -> VecStructOps.lane(null, v, 0));
    expect("neg-lane-null-carrier", IllegalArgumentException.class,
        () -> VecStructOps.lane(k8, null, 0));
    expect("neg-insert-null-kind", IllegalArgumentException.class,
        () -> VecStructOps.insert(null, v, 0L, 0));
    expect("neg-insert-null-carrier", IllegalArgumentException.class,
        () -> VecStructOps.insert(k8, null, 0L, 0));
    expect("neg-shuffle-null-kind", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(null, x, y, new int[4]));
    expect("neg-shuffle-null-x", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, null, y, new int[4]));
    expect("neg-shuffle-null-y", IllegalArgumentException.class,
        () -> VecStructOps.shuffle(Kind.I32x4, x, null, new int[4]));
    expect("neg-pack-len", IllegalArgumentException.class,
        () -> VecStructOps.pack(Kind.I8x16, new long[15]));
    expect("neg-pack-null", IllegalArgumentException.class,
        () -> VecStructOps.pack(Kind.I8x16, null));
    // Frozen factory shape refusals.
    expect("neg-carrier-null-kind", IllegalArgumentException.class,
        () -> VecCarrier.of(null, new long[2]));
    expect("neg-carrier-null-lanes", IllegalArgumentException.class,
        () -> VecCarrier.of(Kind.I64x2, null));
    expect("neg-carrier-len", IllegalArgumentException.class,
        () -> VecCarrier.of(Kind.I64x2, new long[3]));
    expect("neg-carrier-broadcast-null", IllegalArgumentException.class,
        () -> VecCarrier.broadcast(null, 0L));
  }

  /**
   * Carrier isolation: the frozen carrier exposes no mutable array (all
   * instance fields private+final, class final), and behaviorally neither
   * inputs nor results alias carrier state.
   */
  private static void isolation() {
    check("immutable-sealed-class", Modifier.isFinal(VecCarrier.class.getModifiers()));
    Field[] fields = VecCarrier.class.getDeclaredFields();
    boolean allPrivateFinal = fields.length > 0;
    for (Field f : fields) {
      if (f.isSynthetic()) {
        continue;
      }
      allPrivateFinal &= Modifier.isPrivate(f.getModifiers()) && Modifier.isFinal(f.getModifiers());
    }
    check("immutable-private-final-fields", allPrivateFinal);
    // Behavioral: broadcast/pack/insert/shuffle results are fresh objects
    // that never alias the caller's arrays or the inputs.
    Kind k = Kind.I16x8;
    long[] in = pattern(k);
    VecCarrier p = VecStructOps.pack(k, in);
    in[0] = 0x1111111111111111L;
    VecCarrier b = VecStructOps.broadcast(k, 7L);
    VecCarrier q = VecStructOps.insert(k, p, 9L, 0);
    VecCarrier s = VecStructOps.shuffle(k, p, b, new int[] {0, 1, 2, 3, 4, 5, 6, 7});
    check("isolation-fresh-results", q != p && s != p && s != b && b != p);
    // pattern()[0] is -1L; mutating the caller's array must not leak in.
    check("isolation-input-stable", VecStructOps.lane(k, p, 0) == canonRaw(k, -1L));
    // lanes() returns a copy on every call (no aliasing across calls).
    long[] a = p.lanes();
    long[] c = p.lanes();
    check("isolation-lanes-fresh", a != c);
    a[0] = 0x2222222222222222L;
    check("isolation-lanes-copy", p.lane(0) == c[0] && p.lane(0) != a[0]);
  }

  static void run() {
    kindTable();
    for (Kind k : Kind.values()) {
      oneKind(k);
    }
    ghcShuffleRows();
    negatives();
    isolation();
    System.out.println("vecstruct checks passed: " + checks);
  }

  public static void main(String[] args) {
    run();
  }
}
