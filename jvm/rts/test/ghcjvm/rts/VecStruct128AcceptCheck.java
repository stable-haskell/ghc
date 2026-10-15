// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * 128-bit STRUCT acceptance (Goal 0024 SIMD-S1 STRUCT lane, Lane B): the ten
 * baseline shapes (128-bit total: {@code I8x16 I16x8 I32x4 I64x2 W8x16 W16x8
 * W32x4 W64x2 F32x4 F64x2}) re-verified against an independent scalar oracle
 * through the real {@link VecStructOps} carriers.
 *
 * <p>Two independent computations must agree per kind and input 0-7:
 *
 * <ol>
 *   <li>the carrier path: broadcast/insert/pack/shuffle with the EXACT
 *   fixture parameters (lane seeds {@code n+j} for ints/words, {@code
 *   n+j+0.5} for floats; insert index 3, or {@code N-1} when {@code N <=
 *   3}; shuffle mask {@code (2*i+1) mod 2N}), lanes read back
 *   individually;</li>
 *   <li>the scalar path: plain Java arithmetic with no carrier (integer
 *   lanes via narrowing casts, float bits via raw-bit masks, float sums
 *   folded left in the lane type exactly like the slice, then C-style
 *   truncation).</li>
 * </ol>
 *
 * <p>Agreement is LANE-EXACT on all four chain vectors (broadcast,
 * inserted, packed, shuffled) plus the combined {@code sb+3*si+5*sp+7*sh}
 * checksum: 10 kinds x 8 inputs = 80 chain agreements. Shuffle masks are
 * additionally pinned lane-exact: EXHAUSTIVE for 2-lane kinds (all 16
 * pairs) and 4-lane kinds (all 4096 masks), and a STATED 20-mask set for
 * 8-lane kinds / 36-mask set for 16-lane kinds (identity, reverse, all-y,
 * interleave, the fixture mask, every adjacent transposition of identity,
 * every single-from-y row).
 *
 * <p>Coverage stated exactly (what this file does NOT prove): it does not
 * prove every shuffle permutation for 8/16-lane kinds (only the stated
 * mask sets above); it does not cover the 20 non-128-bit kinds (see {@code
 * VecStructCheck} for the per-kind matrices); it does not execute the
 * compiler, emitters, or the 248-row consumer (see {@code
 * VecStructHaskellCheck}, which additionally observes only per-kind
 * checksums, not every lane); and it says nothing about bounce (see {@code
 * VecStructBounceAcceptCheck}, static shape only, never executed).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.VecStruct128AcceptCheck}.
 */
public final class VecStruct128AcceptCheck {
  private VecStruct128AcceptCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  /** Independent integer canonical form via Java narrowing casts. */
  private static long canonInt(VecCarrier.Kind kind, long v) {
    return switch (kind.elemBits) {
      case 8 -> kind.signed ? (byte) v : ((byte) v) & 0xFFL;
      case 16 -> kind.signed ? (short) v : ((short) v) & 0xFFFFL;
      case 32 -> kind.signed ? (int) v : ((int) v) & 0xFFFF_FFFFL;
      default -> v;
    };
  }

  /** Independent float canonical form: direct raw-bit mask/identity. */
  private static long canonBits(VecCarrier.Kind kind, long v) {
    return kind.elemBits == 32 ? v & 0xFFFF_FFFFL : v;
  }

  private static int insertIndex(int lanes) {
    return lanes > 3 ? 3 : lanes - 1;
  }

  private static int[] fixtureMask(int lanes) {
    int[] mask = new int[lanes];
    for (int i = 0; i < lanes; i++) {
      mask[i] = (2 * i + 1) % (2 * lanes);
    }
    return mask;
  }

  /** Integer/word chain agreement for one kind and input: lane-exact plus checksum. */
  private static void intChain(VecCarrier.Kind kind, int n) {
    int lanes = kind.lanes;
    long[] seed = new long[lanes];
    for (int j = 0; j < lanes; j++) {
      seed[j] = n + j;
    }
    // Scalar path: pure narrowing-cast arithmetic, no carriers.
    long[] sb = new long[lanes];
    long[] si = new long[lanes];
    long[] sp = new long[lanes];
    for (int j = 0; j < lanes; j++) {
      sb[j] = canonInt(kind, seed[0]);
      sp[j] = canonInt(kind, seed[j]);
      si[j] = sb[j];
    }
    si[insertIndex(lanes)] = canonInt(kind, seed[1]);
    int[] mask = fixtureMask(lanes);
    long[] sh = new long[lanes];
    for (int i = 0; i < lanes; i++) {
      int s = mask[i];
      sh[i] = s < lanes ? sb[s] : sp[s - lanes];
    }
    long wantSb = 0;
    long wantSi = 0;
    long wantSp = 0;
    long wantSh = 0;
    for (int j = 0; j < lanes; j++) {
      wantSb += sb[j];
      wantSi += si[j];
      wantSp += sp[j];
      wantSh += sh[j];
    }
    long want = wantSb + 3 * wantSi + 5 * wantSp + 7 * wantSh;
    // Carrier path: the real helpers with the exact fixture parameters.
    VecCarrier b = VecStructOps.broadcast(kind, seed[0]);
    VecCarrier c = VecStructOps.insert(kind, b, seed[1], insertIndex(lanes));
    VecCarrier p = VecStructOps.pack(kind, seed.clone());
    VecCarrier h = VecStructOps.shuffle(kind, b, p, mask.clone());
    long gotSb = 0;
    long gotSi = 0;
    long gotSp = 0;
    long gotSh = 0;
    for (int j = 0; j < lanes; j++) {
      long lb = VecStructOps.lane(kind, b, j);
      long lc = VecStructOps.lane(kind, c, j);
      long lp = VecStructOps.lane(kind, p, j);
      long lh = VecStructOps.lane(kind, h, j);
      if (lb != sb[j] || lc != si[j] || lp != sp[j] || lh != sh[j]) {
        throw new AssertionError(kind.name() + " chain n=" + n + " lane " + j
            + " carrier=(" + lb + "," + lc + "," + lp + "," + lh + ")"
            + " scalar=(" + sb[j] + "," + si[j] + "," + sp[j] + "," + sh[j] + ")");
      }
      gotSb += lb;
      gotSi += lc;
      gotSp += lp;
      gotSh += lh;
    }
    long got = gotSb + 3 * gotSi + 5 * gotSp + 7 * gotSh;
    if (got != want) {
      throw new AssertionError(kind.name() + " chain n=" + n + " checksum " + got
          + " != scalar " + want);
    }
  }

  /** Float chain agreement: lane-exact raw bits plus lane-type sums and checksum. */
  private static void floatChain(VecCarrier.Kind kind, int n) {
    int lanes = kind.lanes;
    boolean f32 = kind.elemBits == 32;
    // Scalar seeds in the lane type: (n+j)+0.5, exact for these magnitudes.
    double[] seed = new double[lanes];
    for (int j = 0; j < lanes; j++) {
      seed[j] = n + j + 0.5;
    }
    // Carrier path over raw bits.
    long[] raw = new long[lanes];
    for (int j = 0; j < lanes; j++) {
      raw[j] = f32 ? Float.floatToRawIntBits((float) seed[j]) & 0xFFFF_FFFFL
          : Double.doubleToRawLongBits(seed[j]);
    }
    VecCarrier b = VecStructOps.broadcast(kind, raw[0]);
    VecCarrier c = VecStructOps.insert(kind, b, raw[1], insertIndex(lanes));
    VecCarrier p = VecStructOps.pack(kind, raw.clone());
    int[] mask = fixtureMask(lanes);
    VecCarrier h = VecStructOps.shuffle(kind, b, p, mask.clone());
    // Scalar path: lane-type vectors, left-folded sums, truncation.
    double[] sb = new double[lanes];
    double[] si = new double[lanes];
    double[] sp = new double[lanes];
    for (int j = 0; j < lanes; j++) {
      sb[j] = f32 ? (float) seed[0] : seed[0];
      sp[j] = f32 ? (float) seed[j] : seed[j];
      si[j] = sb[j];
    }
    si[insertIndex(lanes)] = f32 ? (float) seed[1] : seed[1];
    double[] sh = new double[lanes];
    long[] wantBits = new long[4 * lanes];
    for (int j = 0; j < lanes; j++) {
      wantBits[j] = canonBits(kind, rawOf(f32, sb[j]));
      wantBits[lanes + j] = canonBits(kind, rawOf(f32, si[j]));
      wantBits[2 * lanes + j] = canonBits(kind, rawOf(f32, sp[j]));
    }
    for (int i = 0; i < lanes; i++) {
      int s = mask[i];
      sh[i] = s < lanes ? sb[s] : sp[s - lanes];
      wantBits[3 * lanes + i] = canonBits(kind, rawOf(f32, sh[i]));
    }
    double accB = 0;
    double accI = 0;
    double accP = 0;
    double accH = 0;
    for (int j = 0; j < lanes; j++) {
      long lb = VecStructOps.lane(kind, b, j);
      long lc = VecStructOps.lane(kind, c, j);
      long lp = VecStructOps.lane(kind, p, j);
      long lh = VecStructOps.lane(kind, h, j);
      if (lb != wantBits[j] || lc != wantBits[lanes + j] || lp != wantBits[2 * lanes + j]
          || lh != wantBits[3 * lanes + j]) {
        throw new AssertionError(kind.name() + " chain n=" + n + " lane " + j + " bits differ");
      }
      double vb = f32 ? Float.intBitsToFloat((int) lb) : Double.longBitsToDouble(lb);
      double vc = f32 ? Float.intBitsToFloat((int) lc) : Double.longBitsToDouble(lc);
      double vp = f32 ? Float.intBitsToFloat((int) lp) : Double.longBitsToDouble(lp);
      double vh = f32 ? Float.intBitsToFloat((int) lh) : Double.longBitsToDouble(lh);
      if (f32) {
        accB = (float) accB + (float) vb;
        accI = (float) accI + (float) vc;
        accP = (float) accP + (float) vp;
        accH = (float) accH + (float) vh;
      } else {
        accB += vb;
        accI += vc;
        accP += vp;
        accH += vh;
      }
    }
    long got = (long) (f32 ? (float) accB : accB)
        + 3 * (long) (f32 ? (float) accI : accI)
        + 5 * (long) (f32 ? (float) accP : accP)
        + 7 * (long) (f32 ? (float) accH : accH);
    double saccB = 0;
    double saccI = 0;
    double saccP = 0;
    double saccH = 0;
    for (int j = 0; j < lanes; j++) {
      if (f32) {
        saccB = (float) saccB + (float) sb[j];
        saccI = (float) saccI + (float) si[j];
        saccP = (float) saccP + (float) sp[j];
        saccH = (float) saccH + (float) sh[j];
      } else {
        saccB += sb[j];
        saccI += si[j];
        saccP += sp[j];
        saccH += sh[j];
      }
    }
    long want = (long) (f32 ? (float) saccB : saccB)
        + 3 * (long) (f32 ? (float) saccI : saccI)
        + 5 * (long) (f32 ? (float) saccP : saccP)
        + 7 * (long) (f32 ? (float) saccH : saccH);
    if (got != want) {
      throw new AssertionError(kind.name() + " chain n=" + n + " checksum " + got
          + " != scalar " + want);
    }
  }

  private static long rawOf(boolean f32, double v) {
    return f32 ? Float.floatToRawIntBits((float) v) & 0xFFFF_FFFFL
        : Double.doubleToRawLongBits(v);
  }

  /** Verifies one shuffle mask lane-exact against scalar concatenation select. */
  private static void oneMask(VecCarrier.Kind kind, VecCarrier x, VecCarrier y,
      long[] xc, long[] yc, int[] mask) {
    int n = kind.lanes;
    VecCarrier s = VecStructOps.shuffle(kind, x, y, mask.clone());
    for (int i = 0; i < n; i++) {
      int sel = mask[i];
      long want = sel < n ? xc[sel] : yc[sel - n];
      long got = VecStructOps.lane(kind, s, i);
      if (got != want) {
        throw new AssertionError(kind.name() + " shuffle mask[" + i + "]=" + sel
            + " got 0x" + Long.toHexString(got) + " want 0x" + Long.toHexString(want));
      }
    }
  }

  /** Distinct deterministic lanes per kind; float y carries one NaN payload lane. */
  private static long[][] shuffleLanes(VecCarrier.Kind kind) {
    int n = kind.lanes;
    long[] xl = new long[n];
    long[] yl = new long[n];
    for (int i = 0; i < n; i++) {
      if (kind.isFloat) {
        double a = 1.5 + i;
        double c = 101.5 + 3 * i;
        xl[i] = rawOf(kind.elemBits == 32, a);
        yl[i] = rawOf(kind.elemBits == 32, c);
      } else {
        xl[i] = 1000 + 17 * i;
        yl[i] = 2000 + 31 * i;
      }
    }
    if (kind.isFloat) {
      yl[0] = kind.elemBits == 32 ? 0x7FC0BEEFL : 0x7FF80000DEADBEEFL;
    } else {
      xl[0] = -1L;
      yl[n - 1] = 0x123456789ABCDEF0L;
    }
    return new long[][] {xl, yl};
  }

  private static long[] canonAll(VecCarrier.Kind kind, long[] raw) {
    long[] out = new long[raw.length];
    for (int i = 0; i < out.length; i++) {
      out[i] = kind.isFloat ? canonBits(kind, raw[i]) : canonInt(kind, raw[i]);
    }
    return out;
  }

  /**
   * Stated mask set for 8/16-lane kinds: identity, reverse, all-y,
   * interleave, fixture mask, every adjacent transposition of identity
   * ({@code N-1}), every single-from-y row ({@code N}). Returns the count.
   */
  private static int statedMasks(VecCarrier.Kind kind) {
    int n = kind.lanes;
    long[][] lanes = shuffleLanes(kind);
    VecCarrier x = VecStructOps.pack(kind, lanes[0]);
    VecCarrier y = VecStructOps.pack(kind, lanes[1]);
    long[] xc = canonAll(kind, lanes[0]);
    long[] yc = canonAll(kind, lanes[1]);
    int count = 0;
    int[] identity = new int[n];
    int[] reverse = new int[n];
    int[] allY = new int[n];
    int[] interleave = new int[n];
    for (int i = 0; i < n; i++) {
      identity[i] = i;
      reverse[i] = n - 1 - i;
      allY[i] = n + i;
      interleave[i] = (i % 2 == 0) ? i / 2 : n + (n - 1 - i / 2);
    }
    oneMask(kind, x, y, xc, yc, identity);
    count++;
    oneMask(kind, x, y, xc, yc, reverse);
    count++;
    oneMask(kind, x, y, xc, yc, allY);
    count++;
    oneMask(kind, x, y, xc, yc, interleave);
    count++;
    oneMask(kind, x, y, xc, yc, fixtureMask(n));
    count++;
    for (int t = 0; t < n - 1; t++) {
      int[] swap = identity.clone();
      swap[t] = t + 1;
      swap[t + 1] = t;
      oneMask(kind, x, y, xc, yc, swap);
      count++;
    }
    for (int t = 0; t < n; t++) {
      int[] row = identity.clone();
      row[t] = n + t;
      oneMask(kind, x, y, xc, yc, row);
      count++;
    }
    return count;
  }

  /** Exhaustive masks for 2/4-lane kinds: all {@code (2N)^N}. Returns the count. */
  private static int exhaustiveMasks(VecCarrier.Kind kind) {
    int n = kind.lanes;
    if (n != 2 && n != 4) {
      throw new AssertionError(kind.name() + ": exhaustive only for N=2/4");
    }
    long[][] lanes = shuffleLanes(kind);
    VecCarrier x = VecStructOps.pack(kind, lanes[0]);
    VecCarrier y = VecStructOps.pack(kind, lanes[1]);
    long[] xc = canonAll(kind, lanes[0]);
    long[] yc = canonAll(kind, lanes[1]);
    int base = 2 * n;
    int total = 1;
    for (int i = 0; i < n; i++) {
      total *= base;
    }
    int[] mask = new int[n];
    for (int m = 0; m < total; m++) {
      int v = m;
      for (int i = 0; i < n; i++) {
        mask[i] = v % base;
        v /= base;
      }
      oneMask(kind, x, y, xc, yc, mask);
    }
    return total;
  }

  public static void main(String[] args) {
    String[] names = {"I8x16", "I16x8", "I32x4", "I64x2", "W8x16", "W16x8",
        "W32x4", "W64x2", "F32x4", "F64x2"};
    int lanes8or16 = 0;
    int chains = 0;
    int masks = 0;
    for (String name : names) {
      VecCarrier.Kind kind = VecCarrier.Kind.valueOf(name);
      boolean wantSigned = name.charAt(0) == 'I';
      boolean wantFloat = name.charAt(0) == 'F';
      check("128-" + name + "-shape", kind.lanes * kind.elemBits == 128
          && kind.signed == wantSigned && kind.isFloat == wantFloat);
      for (int n = 0; n < 8; n++) {
        if (kind.isFloat) {
          floatChain(kind, n);
        } else {
          intChain(kind, n);
        }
        chains++;
      }
      check("128-" + name + "-chain-x8-lane-exact", true);
      if (kind.lanes <= 4) {
        int total = exhaustiveMasks(kind);
        masks += total;
        check("128-" + name + "-shuffle-exhaustive-x" + total, true);
      } else {
        int total = statedMasks(kind);
        masks += total;
        lanes8or16++;
        int want = 5 + (kind.lanes - 1) + kind.lanes;
        check("128-" + name + "-shuffle-stated-x" + total, total == want);
      }
    }
    check("128-ten-kinds", names.length == 10 && lanes8or16 == 4);
    System.out.println("vecstruct-128accept PASS chains=" + chains + " shuffle=" + masks
        + " kinds=10 checks=" + checks);
    System.out.println("NOT-COVERED: permutations beyond the stated 20/36-mask sets for"
        + " 8/16-lane kinds; the 20 non-128-bit kinds; compiler/emitter/consumer paths;"
        + " bounce (static shape only, never executed).");
  }
}
