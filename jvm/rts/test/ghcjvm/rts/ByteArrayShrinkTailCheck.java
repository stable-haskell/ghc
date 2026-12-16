// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Triad for Note [Shrink tail zero without segment materialization] in
 * {@link ByteArray}: shrinking an unexposed (never-segment-materialized),
 * unpinned array zeroes the dropped tail directly in {@code words[]} and
 * must not allocate the first {@code heapEnvelope}/{@code heapView}.
 *
 * <p>Regression (failing-first): pre-fix, {@code shrinkLocked} forces
 * {@code heapView().asSlice(...).fill(0)}, so both segment fields become
 * non-null on the unexposed lane; this check requires them still null.
 *
 * <p>Positive: byte-exact tail zeroing, preserved head bytes and preserved
 * padding beyond capacity over ragged/aligned capacities, the in-place
 * {@code resize} shrink leg, and freeze-alias length identity.
 *
 * <p>Negative: frozen shrink/resize refuse, out-of-range shrink refuses,
 * and the pinned / already-exposed shapes still zero via the general path.
 *
 * <p>Overflow regression: for capacities in {@code [2147483641,
 * Integer.MAX_VALUE]} an {@code int} {@code wordStart + 8} wraps negative,
 * spuriously whole-word-zeroing the final partial word (corrupting the
 * padding lane at/above capacity) when {@code from} is at/before the word
 * start, and collapsing {@code hi} below {@code lo} (clearing nothing)
 * when {@code from} is inside it. {@link
 * ByteArray#shrinkTailWordZeroMask} is exercised arithmetically at those
 * exact capacities -- no near-2GiB array is allocated. The triad also
 * covers a live {@code pin()} native view and freeze-alias segments.
 *
 * <p>Joint gate: aligned {@code writeInt64} on the locked {@code words[]}
 * lane composed with a mid-word shrink, freeze aliases and {@code pin()}
 * published views (both pin-after-shrink and live-pin shapes), in both
 * directions against the unaligned segment fallback, verifying exact
 * retained bytes, the zeroed tail, and preserved padding.
 *
 * <p>Run: {@code make rts-bytearray-shrink-tail-check}, or {@code java -cp
 * <rts>:<rts-test> ghcjvm.rts.ByteArrayShrinkTailCheck} against prebuilt
 * artifacts.
 */
public final class ByteArrayShrinkTailCheck {
  private ByteArrayShrinkTailCheck() {}

  private static final boolean LE = ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;
  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();
  private static Field wordsF;
  private static Field envelopeF;
  private static Field viewF;
  private static Method heapViewM;

  public static void main(String[] args) throws Exception {
    wordsF = ByteArray.class.getDeclaredField("words");
    envelopeF = ByteArray.class.getDeclaredField("heapEnvelope");
    viewF = ByteArray.class.getDeclaredField("heapView");
    heapViewM = ByteArray.class.getDeclaredMethod("heapView");
    for (Field f : new Field[] {wordsF, envelopeF, viewF}) {
      f.setAccessible(true);
    }
    heapViewM.setAccessible(true);
    try {
      gateRegressionUnexposed();
      gateOverflowArithmetic();
      gatePositiveBoundaries();
      gateNegativeRefusals();
      gateJointAlignedShrink();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "ByteArrayShrinkTailCheck: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void expect(Class<? extends Throwable> cls, Runnable r, String name) {
    total++;
    try {
      r.run();
      failures.add(name + ": no throw");
      System.out.println("FAIL " + name + ": no throw");
    } catch (Throwable t) {
      if (cls.isInstance(t)) {
        passed++;
        System.out.println("ok " + name);
      } else {
        failures.add(name + ": wrong " + t.getClass().getName() + ": " + t.getMessage());
        System.out.println("FAIL " + name + ": wrong " + t);
      }
    }
  }

  private static long[] words(ByteArray ba) throws Exception {
    return (long[]) wordsF.get(ba);
  }

  private static byte[] snapshot(long[] w) {
    byte[] out = new byte[w.length * 8];
    for (int i = 0; i < out.length; i++) {
      out[i] = (byte) (w[i >>> 3] >>> ((i & 7) << 3));
    }
    return out;
  }

  /** Fills every backing byte (padding included) bypassing all lanes. */
  private static byte[] filled(ByteArray ba) throws Exception {
    long[] w = words(ba);
    for (int i = 0; i < w.length * 8; i++) {
      w[i >>> 3] |= (long) (byte) (i * 31 + 17) << ((i & 7) << 3);
    }
    return snapshot(w);
  }

  private static boolean unexposed(ByteArray ba) throws Exception {
    return envelopeF.get(ba) == null && viewF.get(ba) == null;
  }

  /** Independent per-byte oracle for {@link ByteArray#shrinkTailWordZeroMask}. */
  private static long expectedMask(int from, int to, int wi) {
    long wordStart = ((long) wi) << 3;
    long mask = 0L;
    for (long b = Math.max((long) from, wordStart);
        b < Math.min((long) to, wordStart + 8L); b++) {
      mask |= 0xFFL << ((b - wordStart) << 3);
    }
    return mask;
  }

  private static void checkMask(String name, int from, int to, int wi, long want) {
    long got = ByteArray.shrinkTailWordZeroMask(from, to, wi);
    check(got == want && got == expectedMask(from, to, wi), name,
        "from=" + from + " to=" + to + " wi=" + wi + " got=0x" + Long.toHexString(got)
            + " want=0x" + Long.toHexString(want));
  }

  /** Native-view bytes: head preserved, [nl,cap) zero. Caller sets limit >= cap. */
  private static boolean nativeTailZeroed(ByteBuffer view, byte[] before, int cap, int nl) {
    if (view.capacity() < cap) {
      return false;
    }
    for (int i = 0; i < cap; i++) {
      byte want = i < nl ? before[i] : 0;
      if (view.get(i) != want) {
        return false;
      }
    }
    return true;
  }

  /** Head preserved, [nl,cap) zeroed, padding at/above cap preserved. */
  private static boolean tailZeroed(byte[] before, byte[] after, int cap, int nl) {
    if (after.length != before.length) {
      return false;
    }
    for (int i = 0; i < after.length; i++) {
      byte want = i < nl ? before[i] : (i < cap ? 0 : before[i]);
      if (after[i] != want) {
        return false;
      }
    }
    return true;
  }

  /** Independent little-endian {@code long} image oracle helpers. */
  private static void put64LE(byte[] b, int off, long v) {
    for (int k = 0; k < 8; k++) {
      b[off + k] = (byte) (v >>> (8 * k));
    }
  }

  private static long get64LE(byte[] b, int off) {
    long v = 0L;
    for (int k = 7; k >= 0; k--) {
      v = (v << 8) | (b[off + k] & 0xFFL);
    }
    return v;
  }

  private static byte[] tailZeroCopy(byte[] src, int from, int to) {
    byte[] copy = src.clone();
    Arrays.fill(copy, from, to, (byte) 0);
    return copy;
  }

  /** Published-view bytes {@code [0, len)} exactly equal the oracle head. */
  private static boolean nativeRetained(ByteBuffer view, byte[] expected, int len) {
    if (view.limit() < len || view.capacity() < len) {
      return false;
    }
    for (int i = 0; i < len; i++) {
      if (view.get(i) != expected[i]) {
        return false;
      }
    }
    return true;
  }

  private static void gateRegressionUnexposed() throws Exception {
    if (!LE) {
      System.out.println("skip unexposed-lane assertions on non-LE host");
      return;
    }
    ByteArray ba = new ByteArray(13);
    byte[] before = filled(ba);
    check(unexposed(ba), "regr-setup-unexposed", "segments materialized at birth");
    ba.shrink(5);
    check(unexposed(ba), "regr-shrink-avoids-first-envelope",
        "shrink materialized heapEnvelope/heapView");
    check(ba.length() == 5 && tailZeroed(before, snapshot(words(ba)), 13, 5),
        "regr-shrink-tail-zero", "length=" + ba.length());
    // Empty tail (newLogical == capacity) must not materialize either.
    ByteArray same = new ByteArray(8);
    filled(same);
    same.shrink(8);
    check(unexposed(same) && same.length() == 8, "regr-empty-tail-no-materialize",
        "empty-tail shrink materialized a segment");
  }

  /**
   * Exact high-range arithmetic (no allocation): capacities
   * {@code [2147483641, Integer.MAX_VALUE]} overflow an {@code int}
   * {@code wordStart + 8}. The old guard treated the final partial word as
   * whole (mask {@code -1L}, corrupting padding) from the word start, and
   * as empty (mask {@code 0L}) from inside the word; both shapes are pinned
   * here against literal masks plus a per-byte oracle sweep.
   */
  private static void gateOverflowArithmetic() {
    int max = Integer.MAX_VALUE;
    int lastWi = (max - 1) >>> 3; // word starting at 2147483640
    // Regression: from == wordStart. Old int guard: wordStart+8 wraps to
    // Integer.MIN_VALUE <= to, so whole-word store zeroed byte 2147483647,
    // which is padding at/above capacity. Correct: low 7 lanes only.
    checkMask("regr-overflow-final-partial-at-wordstart", max - 7, max, lastWi,
        0x00FFFFFFFFFFFFFFL);
    // Regression: from inside the final word. Old partial hi wrapped
    // negative, so nothing was cleared. Correct: lanes 4..6.
    checkMask("regr-overflow-final-partial-inside-word", max - 3, max, lastWi,
        0x00FFFFFF00000000L);
    // Regression: smallest overflowing capacity. Correct: lane 0 only.
    checkMask("regr-overflow-min-cap-final-partial", max - 7, max - 6, lastWi, 0xFFL);
    // Regression: last in-capacity byte only. Correct: lane 6 only.
    checkMask("regr-overflow-final-partial-last-byte", max - 1, max, lastWi,
        0x00FF000000000000L);
    // Positive sweep: every overflowing capacity, from at the final word
    // start, inside it, at its last byte, and empty (from == to).
    for (int offset = 6; offset >= 0; offset--) {
      int cap = max - offset;
      int wi = (cap - 1) >>> 3;
      int wordStart = wi << 3;
      int[] froms = {wordStart, wordStart + 1, cap - 1, cap};
      for (int from : froms) {
        checkMask("pos-overflow-sweep-cap" + cap + "-from" + from, from, cap, wi,
            expectedMask(from, cap, wi));
      }
    }
    // Positive controls below / inside the overflow zone.
    checkMask("pos-overflow-whole-word-below-zone", max - 15, max - 7, lastWi - 1, -1L);
    checkMask("pos-overflow-whole-word-interior", 0, max - 7, lastWi - 1, -1L);
    checkMask("pos-overflow-disjoint-word-above-range", 0, 8, lastWi, 0L);
    checkMask("pos-overflow-empty-range-at-max", max, max, lastWi, 0L);
    checkMask("pos-overflow-word-below-range-disjoint", max - 7, max, lastWi - 1, 0L);
  }

  private static void gatePositiveBoundaries() throws Exception {
    if (!LE) {
      System.out.println("skip boundary property on non-LE host");
      return;
    }
    int[] caps = {0, 1, 7, 8, 9, 13, 16, 17, 31, 64, 65};
    for (int cap : caps) {
      int[] targets = {0, Math.min(1, cap), cap / 2, Math.max(0, cap - 1), cap};
      for (int nl : targets) {
        ByteArray ba = new ByteArray(cap);
        byte[] before = filled(ba);
        ba.shrink(nl);
        boolean ok = ba.length() == nl
            && tailZeroed(before, snapshot(words(ba)), cap, nl)
            && unexposed(ba);
        check(ok, "pos-shrink-cap" + cap + "-to-" + nl,
            "len=" + ba.length() + " unexposed=" + unexposed(ba));
        ByteArray rz = new ByteArray(cap);
        byte[] rBefore = filled(rz);
        ByteArray out = rz.resize(nl);
        boolean rok = out == rz && rz.length() == nl
            && tailZeroed(rBefore, snapshot(words(rz)), cap, nl)
            && unexposed(rz);
        check(rok, "pos-resize-cap" + cap + "-to-" + nl,
            "identity=" + (out == rz) + " len=" + rz.length());
      }
    }
    // Freeze alias shares the length owner: owner shrink is visible on it.
    ByteArray owner = new ByteArray(13);
    byte[] before = filled(owner);
    ByteArray frozen = owner.freeze();
    owner.shrink(5);
    check(frozen.length() == 5 && tailZeroed(before, snapshot(words(owner)), 13, 5),
        "pos-freeze-alias-length-identity", "alias len=" + frozen.length());
    // Alias with its own materialized segment: owner is still unexposed, so
    // the words[] short path runs; the alias segment views the same array.
    ByteArray aliasOwner = new ByteArray(13);
    byte[] aBefore = filled(aliasOwner);
    ByteArray alias = aliasOwner.freeze();
    heapViewM.invoke(alias);
    aliasOwner.shrink(5);
    check(words(alias) == words(aliasOwner) && alias.length() == 5
            && tailZeroed(aBefore, snapshot(words(aliasOwner)), 13, 5),
        "pos-alias-segment-shares-words", "alias len=" + alias.length());
    // Grow-after-shrink re-exposes the zeroed tail in place: bytes
    // [5,13) read zero, head and padding survive, still unexposed.
    ByteArray grow = new ByteArray(13);
    byte[] gBefore = filled(grow);
    grow.shrink(5);
    ByteArray grown = grow.resize(8);
    check(grown == grow && grow.length() == 8 && unexposed(grow)
            && tailZeroed(gBefore, snapshot(words(grow)), 13, 5),
        "pos-grow-after-shrink-reexposes-zeroed-tail", "len=" + grow.length());
  }

  private static void gateNegativeRefusals() throws Exception {
    // Frozen shrink/resize refuse before touching storage.
    ByteArray ba = new ByteArray(16);
    byte[] before = filled(ba);
    ByteArray frozen = ba.freeze();
    expect(IllegalStateException.class, () -> frozen.shrink(4), "neg-frozen-shrink");
    expect(IllegalStateException.class, () -> frozen.resize(4), "neg-frozen-resize");
    check(ba.length() == 16 && tailZeroed(before, snapshot(words(ba)), 16, 16),
        "neg-frozen-untouched", "len=" + ba.length());
    // Out-of-range shrink refuses and keeps the length.
    ByteArray mutable = new ByteArray(10);
    filled(mutable);
    expect(IndexOutOfBoundsException.class, () -> mutable.shrink(-1), "neg-shrink-negative");
    expect(IndexOutOfBoundsException.class, () -> mutable.shrink(11), "neg-shrink-past-length");
    check(mutable.length() == 10, "neg-refused-length-kept", "len=" + mutable.length());
    // Already-exposed arrays take the general segment path, still zeroed.
    ByteArray exposed = new ByteArray(13);
    byte[] eBefore = filled(exposed);
    heapViewM.invoke(exposed);
    exposed.shrink(5);
    check(exposed.length() == 5 && tailZeroed(eBefore, snapshot(words(exposed)), 13, 5),
        "neg-exposed-general-path-zeroes", "len=" + exposed.length());
    // Pinned-at-birth arrays (no pin() call, no native view) keep working.
    ByteArray pinned = new ByteArray(16, true);
    byte[] pBefore = filled(pinned);
    pinned.shrink(6);
    check(pinned.length() == 6 && tailZeroed(pBefore, snapshot(words(pinned)), 16, 6),
        "neg-pinned-at-birth-shrink-zeroes", "len=" + pinned.length());
    // Live pin(): a real native view exists, so shrink must take the
    // general path and zero BOTH words[] and the native view.
    ByteArray pinnedLive = new ByteArray(16);
    byte[] plBefore = filled(pinnedLive);
    ByteBuffer live = pinnedLive.pin();
    check(live.isDirect() && nativeTailZeroed(live, plBefore, 16, 16),
        "neg-pin-live-view-materialized", "direct=" + live.isDirect());
    pinnedLive.shrink(6);
    check(pinnedLive.length() == 6
            && tailZeroed(plBefore, snapshot(words(pinnedLive)), 16, 6)
            && nativeTailZeroed(live, plBefore, 16, 6),
        "neg-pin-live-native-tail-zeroed", "len=" + pinnedLive.length());
    // Live pin seen through a freeze alias: owner shrink zeroes the shared
    // native view; the alias observes the shrunk length and zeroed tail.
    ByteArray pinOwner = new ByteArray(13);
    byte[] paBefore = filled(pinOwner);
    ByteBuffer pinView = pinOwner.pin();
    ByteArray pinAlias = pinOwner.freeze();
    pinOwner.shrink(5);
    ByteBuffer aliasNative = pinAlias.pin().duplicate();
    aliasNative.limit(13);
    check(pinAlias.length() == 5 && nativeTailZeroed(pinView, paBefore, 13, 5)
            && nativeTailZeroed(aliasNative, paBefore, 13, 5)
            && tailZeroed(paBefore, snapshot(words(pinOwner)), 13, 5),
        "neg-pin-live-alias-native-tail-zeroed", "alias len=" + pinAlias.length());
    // Invalid high-range mask inputs refuse deterministically.
    int max = Integer.MAX_VALUE;
    int lastWi = (max - 1) >>> 3;
    expect(IllegalArgumentException.class,
        () -> ByteArray.shrinkTailWordZeroMask(max, max - 7, lastWi),
        "neg-mask-inverted-high-range");
    expect(IllegalArgumentException.class,
        () -> ByteArray.shrinkTailWordZeroMask(-1, 8, 0), "neg-mask-negative-from");
    expect(IllegalArgumentException.class,
        () -> ByteArray.shrinkTailWordZeroMask(Integer.MIN_VALUE, 0, 0),
        "neg-mask-min-from");
    expect(IllegalArgumentException.class,
        () -> ByteArray.shrinkTailWordZeroMask(0, 8, -1), "neg-mask-negative-word-index");
    // Invalid high-range lengths refuse and keep the length.
    ByteArray small = new ByteArray(10);
    filled(small);
    expect(IndexOutOfBoundsException.class, () -> small.shrink(max), "neg-shrink-max-int");
    expect(IndexOutOfBoundsException.class, () -> small.resize(Integer.MIN_VALUE),
        "neg-resize-min-int");
    check(small.length() == 10, "neg-invalid-high-length-kept", "len=" + small.length());
  }

  /**
   * Joint discriminating regression: the aligned {@code words[]} lane and
   * the direct shrink-tail zero composed on one array, then observed
   * through freeze aliases and published {@code pin()} views. The locked
   * lane is forced exactly as in {@code ByteArrayWriteInt64AlignedCheck}
   * ({@code invalidateNoPinOrShrink}); {@code shrink}/{@code pin} then keep
   * it retired for the rest of this gate. A composition defect in either
   * lane (stale segment copy, wrong partial-word mask, tail resurrected by
   * pin/unpin) breaks the byte-exact oracle cross-checks below.
   */
  private static void gateJointAlignedShrink() throws Exception {
    if (!LE) {
      System.out.println("skip joint aligned-shrink gate on non-LE host");
      return;
    }
    RtsSwitchPoints.invalidateNoPinOrShrink();
    // Aligned writes -> mid-word shrink -> freeze alias + published views.
    {
      ByteArray ba = new ByteArray(29);
      byte[] exp = filled(ba);
      ba.writeInt64(0, 0x0102030405060708L);
      put64LE(exp, 0, 0x0102030405060708L);
      ba.writeInt64(8, 0x1122334455667788L);
      put64LE(exp, 8, 0x1122334455667788L);
      ba.writeInt64(16, 0xA0A1A2A3A4A5A6A7L);
      put64LE(exp, 16, 0xA0A1A2A3A4A5A6A7L);
      check(unexposed(ba), "joint-aligned-writes-stay-unexposed",
          "aligned locked writes materialized a segment");
      ByteArray alias = ba.freeze();
      ba.shrink(13);
      byte[] wordsExp = tailZeroCopy(exp, 13, 29);
      check(ba.length() == 13 && alias.length() == 13
              && Arrays.equals(wordsExp, snapshot(words(ba)))
              && tailZeroed(exp, snapshot(words(ba)), 29, 13),
          "joint-aligned-shrink-tail", "len=" + ba.length());
      ByteBuffer aliasNative = alias.pin();
      check(aliasNative.limit() == 13 && nativeRetained(aliasNative, wordsExp, 13),
          "joint-frozen-alias-published-retained", "limit=" + aliasNative.limit());
      check(alias.readInt64(0) == get64LE(wordsExp, 0)
              && alias.readInt64(5) == get64LE(wordsExp, 5),
          "joint-alias-cross-lane-reads", "alias read mismatch");
      ByteBuffer publishedView = ba.pin();
      check(publishedView.limit() == 13 && nativeRetained(publishedView, wordsExp, 13),
          "joint-pin-published-retained", "limit=" + publishedView.limit());
      ba.unpin();
      check(Arrays.equals(wordsExp, snapshot(words(ba))),
          "joint-unpin-preserves-tail-and-padding", "words changed across unpin");
      ba.resize(29);
      check(ba.length() == 29 && ba.readInt64(13) == 0L && ba.readInt64(21) == 0L
              && ba.readInt64(0) == get64LE(wordsExp, 0)
              && Arrays.equals(wordsExp, snapshot(words(ba))),
          "joint-regrow-reexposes-zeroed-tail", "len=" + ba.length());
    }
    // Unaligned fallback, direction A: aligned -> shrink -> unaligned.
    {
      ByteArray ba = new ByteArray(32);
      byte[] exp = filled(ba);
      long[] ws = {0x0102030405060708L, 0x1122334455667788L,
          0xA0A1A2A3A4A5A6A7L, 0xD0D1D2D3D4D5D6D7L};
      for (int wi = 0; wi < ws.length; wi++) {
        ba.writeInt64(wi * 8, ws[wi]);
        put64LE(exp, wi * 8, ws[wi]);
      }
      ba.shrink(19);
      byte[] retained = tailZeroCopy(exp, 19, 32);
      long u = 0x0102030405060708L;
      ba.writeInt64(11, u);
      put64LE(retained, 11, u);
      boolean exposed = viewF.get(ba) != null;
      ByteBuffer publishedView = ba.pin();
      boolean published = nativeRetained(publishedView, retained, 19);
      ba.unpin();
      check(exposed && published
              && Arrays.equals(retained, snapshot(words(ba)))
              && ba.readInt64(11) == u && ba.readInt64(5) == get64LE(retained, 5)
              && ba.readInt64(0) == ws[0],
          "joint-aligned-shrink-then-unaligned", "aligned->shrink->unaligned mismatch");
    }
    // Unaligned fallback, direction B: unaligned -> shrink -> aligned.
    {
      ByteArray ba = new ByteArray(32);
      byte[] exp = filled(ba);
      long u = 0x0102030405060708L;
      ba.writeInt64(3, u);
      put64LE(exp, 3, u);
      boolean exposed = viewF.get(ba) != null;
      long w24 = 0xD0D1D2D3D4D5D6D7L;
      ba.writeInt64(24, w24);
      put64LE(exp, 24, w24);
      ba.shrink(14);
      byte[] retained = tailZeroCopy(exp, 14, 32);
      check(ba.readInt64(3) == u, "joint-unaligned-after-shrink", "lost unaligned word");
      // The next store overwrites bytes 3..7 of the unaligned lane.
      long a0 = 0x1122334455667788L;
      ba.writeInt64(0, a0);
      put64LE(retained, 0, a0);
      ByteBuffer publishedView = ba.pin();
      boolean published = nativeRetained(publishedView, retained, 14);
      ba.unpin();
      ba.resize(32);
      check(exposed && published
              && Arrays.equals(retained, snapshot(words(ba)))
              && ba.readInt64(0) == a0 && ba.readInt64(3) == get64LE(retained, 3)
              && ba.readInt64(24) == 0L,
          "joint-unaligned-shrink-then-aligned", "unaligned->shrink->aligned mismatch");
    }
    // Live pin published before aligned writes: shrink zeroes both stores.
    {
      ByteArray ba = new ByteArray(26);
      byte[] exp = filled(ba);
      ByteBuffer live = ba.pin();
      ba.writeInt64(0, 0x0102030405060708L);
      put64LE(exp, 0, 0x0102030405060708L);
      ba.writeInt64(8, 0x1122334455667788L);
      put64LE(exp, 8, 0x1122334455667788L);
      ba.writeInt64(16, 0xA0A1A2A3A4A5A6A7L);
      put64LE(exp, 16, 0xA0A1A2A3A4A5A6A7L);
      ba.shrink(11);
      byte[] retained = tailZeroCopy(exp, 11, 26);
      ByteArray alias = ba.freeze();
      ByteBuffer aliasNative = alias.pin();
      boolean aliasOk = alias.length() == 11 && aliasNative.limit() == 11
          && nativeRetained(aliasNative, retained, 11);
      boolean liveOk = nativeRetained(live, retained, 11)
          && nativeTailZeroed(live, exp, 26, 11);
      ba.unpin();
      ba.resize(26);
      check(aliasOk && liveOk
              && Arrays.equals(retained, snapshot(words(ba)))
              && ba.readInt64(16) == 0L && ba.readInt64(3) == get64LE(retained, 3),
          "joint-livepin-aligned-shrink-alias", "live-pin shrink composition mismatch");
    }
    gateJointNegatives();
  }

  /** Negative joint cases: refusals past the shrunk length, storage intact. */
  private static void gateJointNegatives() throws Exception {
    RtsSwitchPoints.invalidateNoPinOrShrink();
    ByteArray ba = new ByteArray(29);
    filled(ba);
    ba.writeInt64(0, 0x0102030405060708L);
    ba.writeInt64(8, 0x1122334455667788L);
    ByteArray alias = ba.freeze();
    ba.shrink(13);
    byte[] before = snapshot(words(ba));
    expect(IndexOutOfBoundsException.class, () -> ba.writeInt64(8, -1L),
        "joint-neg-aligned-past-shrunk-length");
    expect(IndexOutOfBoundsException.class, () -> ba.writeInt64(6, -1L),
        "joint-neg-unaligned-past-shrunk-length");
    expect(IllegalStateException.class, () -> alias.writeInt64(0, -1L),
        "joint-neg-frozen-aligned-write");
    expect(IllegalStateException.class, () -> alias.writeInt64(3, -1L),
        "joint-neg-frozen-unaligned-write");
    check(ba.length() == 13 && Arrays.equals(before, snapshot(words(ba))),
        "joint-neg-refusals-leave-storage-untouched", "len=" + ba.length());
    // Pinned shape: aligned/unaligned writes past the shrunk length refuse
    // and the published native tail stays zero.
    ByteArray pinned = new ByteArray(16);
    filled(pinned);
    pinned.writeInt64(8, 0x1122334455667788L);
    byte[] pBefore = snapshot(words(pinned));
    ByteBuffer live = pinned.pin();
    pinned.shrink(8);
    byte[] pSnap = snapshot(words(pinned));
    expect(IndexOutOfBoundsException.class, () -> pinned.writeInt64(8, -1L),
        "joint-neg-pinned-aligned-past-length");
    expect(IndexOutOfBoundsException.class, () -> pinned.writeInt64(1, -1L),
        "joint-neg-pinned-unaligned-past-length");
    check(Arrays.equals(pSnap, snapshot(words(pinned)))
            && nativeTailZeroed(live, pBefore, 16, 8),
        "joint-neg-pinned-refusals-keep-zero-tail", "pinned tail changed");
  }
}
