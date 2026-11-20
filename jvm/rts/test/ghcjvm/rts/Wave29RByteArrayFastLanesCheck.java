// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Method;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 29R Gate-1 check: local {@code unpinnedAtBirth} fast lanes in
 * {@link ByteArray} ({@code zeroFence}, {@code singleCapWords},
 * {@code unpinnedEffLimbsOrNeg}, {@code wordsIfUnpinned},
 * {@code enterAtomicWordsFast}).
 *
 * <p>Covers the unpinned-birth fast lane (atomic CAS/fetchAdd/read/write
 * parity on aligned offsets, OOB/unaligned/frozen refusals), pinned-at-birth
 * arrays (exact locked path), alias/view propagation
 * ({@code freeze}/{@code thaw}/{@code wrapWords}), post-{@code shrink}
 * {@code SP_NO_PIN_OR_SHRINK} invalidation (shrunk bounds respected), and a
 * multi-threaded CAS/fetchAdd stress run over the cold epoch leg with exact
 * sum verification. Runs in both default and
 * {@code -Dghcjvm.fastRuntime=true -Dghcjvm.allowUserFfi=true} modes.
 */
public final class Wave29RByteArrayFastLanesCheck {
  private Wave29RByteArrayFastLanesCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static final Method ENTER_FAST;

  static {
    try {
      ENTER_FAST = ByteArray.class.getDeclaredMethod("enterAtomicWordsFast", int.class);
      ENTER_FAST.setAccessible(true);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private static int enterFast(ByteArray ba, int i) {
    try {
      return (int) ENTER_FAST.invoke(ba, i);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("enterAtomicWordsFast reflection failed", e);
    }
  }

  private static void expectThrow(String label, Runnable r) {
    try {
      r.run();
    } catch (RuntimeException | Error e) {
      passed++;
      return;
    }
    throw new AssertionError("FAIL " + label + ": expected refusal, none thrown");
  }

  /** Unpinned-birth fast lane: guards alive, direct -2 routing + op parity. */
  private static void unpinnedBirthFastLane() {
    RtsSwitchPoints.resetForTests();
    ByteArray a = new ByteArray(64);
    check("birthUnpinned", a.isUnpinnedAtBirth(), "new ByteArray(64) must be unpinned at birth");
    check("wordsVisible", a.wordsIfUnpinned() != null, "unpinned heap must expose words[]");
    check(
        "enterFastAligned",
        enterFast(a, 0) == -2,
        "aligned in-bounds lane must take the -2 zero-fence leg, got " + enterFast(a, 0));
    check("enterFastOob", enterFast(a, 64) == -1, "offset 64 of 64 must refuse");
    check("enterFastUnaligned", enterFast(a, 4) == -1, "odd 8-byte lane must refuse");
    check("enterFastNeg", enterFast(a, -8) == -1, "negative offset must refuse");

    a.writeInt64(0, 0x1122334455667788L);
    a.writeInt64(8, 0x0102030405060708L);
    a.writeInt64(16, 0x7FFFFFFFFFFFFFFFL);
    check("effLimbs", a.unpinnedEffLimbsOrNeg(8) == 3, "3 nonzero limbs expected");
    check("effLimbsNeg", a.unpinnedEffLimbsOrNeg(-1) == -1, "negative rawLimbs must refuse");
    check("effLimbsOver", a.unpinnedEffLimbsOrNeg(9) == -1, "72B > 64B bound must refuse");

    // Atomic parity on aligned offsets through the -2 leg.
    a.atomicWriteWord(32, 0xDEADBEEFL);
    check("atomicRw", a.atomicReadWord(32) == 0xDEADBEEFL, "read-your-write failed");
    long witness = a.casWord(32, 0xDEADBEEFL, 0xCAFEBABEL);
    check("casWitness", witness == 0xDEADBEEFL, "CAS witness wrong: " + Long.toHexString(witness));
    check("casEffect", a.atomicReadWord(32) == 0xCAFEBABEL, "CAS effect missing");
    long old = a.fetchAddWord(40, 7L);
    check("fetchAddOld", old == 0L, "fetchAdd old value wrong: " + old);
    check("fetchAddNew", a.atomicReadWord(40) == 7L, "fetchAdd effect missing");
    long w64 = a.casInt64(48, 0L, 99L);
    check("cas64", w64 == 0L && a.atomicReadWord(48) == 99L, "casInt64 parity failed");

    // Refusals route to the exact locked body and throw loudly.
    expectThrow("oobRead", () -> a.atomicReadWord(64));
    expectThrow("oobWrite", () -> a.atomicWriteWord(64, 1L));
    expectThrow("unalignedRead", () -> a.atomicReadWord(4));
    expectThrow("frozenRead", () -> a.freeze().atomicReadWord(0));
    expectThrow("frozenWrite", () -> a.freeze().atomicWriteWord(0, 1L));
  }

  /** Pinned-at-birth arrays never fast-lane; locked path stays exact. */
  private static void pinnedAtBirth() {
    RtsSwitchPoints.resetForTests();
    ByteArray p = new ByteArray(64, true);
    check("pinnedBirth", !p.isUnpinnedAtBirth(), "pinned ctor must record birth pinned");
    check("pinnedWordsHidden", p.wordsIfUnpinned() == null, "pinned heap must hide words[]");
    check("pinnedEnterSlow", enterFast(p, 0) != -2, "pinned array must not take the -2 leg");
    p.atomicWriteWord(0, 0x1234L);
    check("pinnedRw", p.atomicReadWord(0) == 0x1234L, "pinned read-your-write failed");
    long w = p.casWord(0, 0x1234L, 0x5678L);
    check("pinnedCas", w == 0x1234L && p.atomicReadWord(0) == 0x5678L, "pinned CAS failed");
    long o = p.fetchAddWord(8, 3L);
    check("pinnedFetchAdd", o == 0L && p.atomicReadWord(8) == 3L, "pinned fetchAdd failed");
    check("pinnedEffLimbs", p.unpinnedEffLimbsOrNeg(8) == -1, "pinned array must refuse effLimbs");
  }

  /** freeze/thaw/wrapWords propagate the birth flag exactly. */
  private static void aliasPropagation() {
    RtsSwitchPoints.resetForTests();
    ByteArray m = new ByteArray(64);
    m.writeInt64(0, 42L);
    check("freezeBirth", m.freeze().isUnpinnedAtBirth(), "freeze must propagate birth flag");
    check("thawBirth", m.thaw().isUnpinnedAtBirth(), "thaw must propagate birth flag");
    check(
        "freezeWords",
        m.freeze().wordsIfUnpinned() != null,
        "unpinned freeze alias must expose words[]");
    check("thawWords", m.thaw().wordsIfUnpinned() != null, "unpinned thaw alias must expose words[]");

    ByteArray pm = new ByteArray(64, true);
    check("pinnedFreezeBirth", !pm.freeze().isUnpinnedAtBirth(), "pinned freeze must stay pinned");
    check(
        "pinnedFreezeWords",
        pm.freeze().wordsIfUnpinned() == null,
        "pinned freeze must hide words[]");

    ByteArray w = ByteArray.wrapWords(new long[] {1L, 2L, 3L, 4L}, 32);
    check("wrapBirth", w.isUnpinnedAtBirth(), "wrapWords must be unpinned at birth");
    check("wrapEffLimbs", w.unpinnedEffLimbsOrNeg(4) == 4, "wrapWords effLimbs must be 4");
    check("wrapLen", w.length() == 32, "wrapWords length must be 32, got " + w.length());
  }

  /** Post-shrink: guard falls, shrunk bounds respected, slow path stays exact. */
  private static void shrinkInvalidation() {
    RtsSwitchPoints.resetForTests();
    ByteArray s = new ByteArray(64);
    s.writeInt64(0, 0xAAL);
    s.writeInt64(8, 0xBBL);
    check("preShrinkEff", s.unpinnedEffLimbsOrNeg(8) == 2, "pre-shrink effLimbs must be 2");
    s.shrink(16);
    check("shrinkLen", s.length() == 16, "length must be 16, got " + s.length());
    check(
        "guardFallen",
        !RtsSwitchPoints.isNoPinOrShrink(),
        "shrink must invalidate SP_NO_PIN_OR_SHRINK");
    check("postShrinkEff4", s.unpinnedEffLimbsOrNeg(4) == -1, "32B > shrunk 16B must refuse");
    check("postShrinkEff2", s.unpinnedEffLimbsOrNeg(2) == -1, "dead guard must refuse");
    check("shrinkEnter16", enterFast(s, 16) == -1, "offset 16 of shrunk 16 must refuse");
    expectThrow("shrinkOobWrite", () -> s.atomicWriteWord(16, 1L));
    check("shrinkRead0", s.atomicReadWord(0) == 0xAAL, "shrunk locked-path read failed");
    check("shrinkPayload", s.readInt64(8) == 0xBBL, "shrunk payload corrupted");
  }

  /** Multi-threaded CAS/fetchAdd over the cold epoch leg: exact sums. */
  private static void concurrentStress() throws Exception {
    RtsSwitchPoints.resetForTests();
    // Kill only the single-capability leg: birth-fast dies, the
    // no-pin-or-shrink epoch leg stays enrolled for every thread.
    RtsSwitchPoints.invalidateSingleCapability();
    check(
        "multiCapStaged",
        RtsSwitchPoints.isNoPinOrShrink() && !RtsSwitchPoints.isSingleCapability(),
        "epoch-leg staging failed");
    final ByteArray c = new ByteArray(64);
    final int threads = 8;
    final int iters = 2000;
    ExecutorService pool = Executors.newFixedThreadPool(threads);
    CountDownLatch start = new CountDownLatch(1);
    List<Future<?>> done = new ArrayList<>();
    for (int t = 0; t < threads; t++) {
      done.add(
          pool.submit(
              () -> {
                try {
                  start.await();
                } catch (InterruptedException e) {
                  Thread.currentThread().interrupt();
                  throw new RuntimeException(e);
                }
                for (int k = 0; k < iters; k++) {
                  c.fetchAddWord(0, 1L);
                  long witness;
                  do {
                    witness = c.atomicReadWord(8);
                  } while (c.casWord(8, witness, witness + 1L) != witness);
                }
                return null;
              }));
    }
    start.countDown();
    for (Future<?> f : done) {
      f.get();
    }
    pool.shutdown();
    long expect = (long) threads * iters;
    check("stressFetchAdd", c.atomicReadWord(0) == expect, "fetchAdd sum wrong");
    check("stressCas", c.atomicReadWord(8) == expect, "CAS-inc sum wrong");
  }

  public static void main(String[] args) throws Exception {
    unpinnedBirthFastLane();
    pinnedAtBirth();
    aliasPropagation();
    shrinkInvalidation();
    concurrentStress();
    System.out.println("PASS Wave29RByteArrayFastLanesCheck (" + passed + " checks)");
  }
}
