// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.math.BigInteger;
import java.util.Arrays;
/**
 * Behavioral triad (INV-QUAL-007) for {@link BigNatOps#tryMulWordEntry} /
 * {@link BigNatOps#tryAddEntry} / {@link BigNatOps#tryRemEntry}. Regression:
 * pre-fix base lacks all three methods (link failure); the rem charge
 * regression additionally committed two allocations where the pinned
 * word-divisor branch makes exactly one. An earlier trial also committed the degenerate
 * shortcuts (mulWord by 0/1, zero operands, add with a zero side) that the
 * production body answers by static zero / operand identity.
 * Positive (+): unsigned BigInteger oracle at 1/257/300 limbs, exact
 * withNewWordArrayTrimmed#/bigNatFromWord2# charges, full n+1/max+1 fuel
 * debits, inputs unchanged. Negative (-): degenerate shapes, null/
 * non-ByteArray/pinned/ragged/padded/shrunk/oversize operands, and
 * low-fuel/checking/limit/poll/delivering/stepping/unmounted-scheduled
 * fibers all refuse with registers, counter, and fuel bit-identical.
 * Snapshot regression: a snapshot taken from a frozen-trimmed or virgin
 * operand stays independent when the owner is later shrunk and mutated
 * (owner and thawed-alias writes); entries after the mutation commit the
 * then-current snapshot, and snapshot refusals (thawed, unfrozen-shrunk,
 * over-cap, high-zero) admit nothing.
 * Run (coordinator-owned, both JVMs):
 * {@code java -Dghcjvm.fastRuntime=true -cp <rts>:<rts-test> ghcjvm.rts.BigNatEntryCheck}
 * and, for the fastRuntime-false decline mode, the same without the property.
 */
public final class BigNatEntryCheck {
  private BigNatEntryCheck() {}
  private static int failures;
  private static final Object SENT0 = new Object();
  private static final Object SENT1 = new Object();
  private static void check(String name, boolean ok) {
    if (!ok) { failures++; System.out.println("FAIL " + name); }
  }
  private static Fiber fiber(long fuel) { return fiber(fuel, false); }
  private static Fiber fiber(long fuel, boolean checking) {
    Fiber f = new Fiber(fuel, 1000, checking);
    f.r[0] = SENT0; f.r[1] = SENT1; f.w[0] = 12345L;
    return f;
  }
  private static long[] limbs(int n, long seed) {
    long[] w = new long[n];
    for (int i = 0; i < n; i++) {
      w[i] = 0x9E3779B97F4A7C15L * (seed + i + 1) ^ (0xBF58476D1CE4E5B9L << (i & 7));
    }
    if (n > 0) { w[n - 1] = 0x8000000000000000L | seed; }
    return w;
  }
  private static ByteArray canon(long[] w) {
    return w.length == 0 ? new ByteArray(0) : ByteArray.wrapWords(w, w.length << 3);
  }
  private static BigInteger unsigned(long w) {
    return BigInteger.valueOf(w >>> 1).shiftLeft(1).add(BigInteger.valueOf(w & 1L));
  }
  private static BigInteger oracle(long[] w) {
    BigInteger v = BigInteger.ZERO;
    for (int i = w.length - 1; i >= 0; i--) {
      v = v.shiftLeft(64).add(unsigned(w[i]));
    }
    return v;
  }
  private static ByteArray frozenWide(long[] w) {
    return ByteArray.wrapWords(w, w.length << 3).freeze();
  }
  private static ByteArray frozenTrimmed(long[] capWords, int logical) {
    ByteArray owner = ByteArray.wrapWords(capWords, capWords.length << 3);
    ByteArray frozen = owner.freeze();
    owner.shrink(logical << 3);
    return frozen;
  }
  private static long[] snapshot(ByteArray ba) {
    long[] out = new long[BigNatOps.nLimbs(ba)];
    for (int i = 0; i < out.length; i++) { out[i] = ba.readInt64(i << 3); }
    return out;
  }
  private static void checkPristine(String name, Fiber f, long fuel, long counter) {
    check(name + " r0", f.r[0] == SENT0);
    check(name + " r1", f.r[1] == SENT1);
    check(name + " w0", f.w[0] == 12345L);
    check(name + " fuel", f.fuel == fuel);
    check(name + " counter", AllocationCounterOps.readCurrent(f) == counter);
  }
  private static void refuseMul(String name, Fiber f, Object a, long word) {
    if (f == null) { check(name + " refuses", !BigNatOps.tryMulWordEntry(null, a, word)); return; }
    long fuel = f.fuel; long counter = AllocationCounterOps.readCurrent(f);
    check(name + " refuses", !BigNatOps.tryMulWordEntry(f, a, word));
    checkPristine(name, f, fuel, counter);
  }
  private static void refuseAdd(String name, Fiber f, Object a, Object b) {
    long fuel = f.fuel; long counter = AllocationCounterOps.readCurrent(f);
    check(name + " refuses", !BigNatOps.tryAddEntry(f, a, b));
    checkPristine(name, f, fuel, counter);
  }
  private static void refuseRem(String name, Fiber f, Object a, Object b) {
    if (f == null) { check(name + " refuses", !BigNatOps.tryRemEntry(null, a, b)); return; }
    long fuel = f.fuel; long counter = AllocationCounterOps.readCurrent(f);
    check(name + " refuses", !BigNatOps.tryRemEntry(f, a, b));
    checkPristine(name, f, fuel, counter);
  }
  private static void checkRemStorage() {
    ByteArray a = canon(new long[] {100L});
    ByteArray wide = frozenWide(limbs(8, 41));
    Fiber f = fiber(1000);
    refuseRem("wide divisor", f, a, wide);
    // Regression: a rejected eight-limb divisor used to incur a full
    // snapshot before the width check. Detect that copy by payload alone,
    // independent of object header size, when allocation counters exist.
    if (java.lang.management.ManagementFactory.getThreadMXBean()
        instanceof com.sun.management.ThreadMXBean bean
        && bean.isThreadAllocatedMemorySupported() && bean.isThreadAllocatedMemoryEnabled()) {
      int trials = 20_000;
      for (int round = 0; round < 2; round++) {
        long start = bean.getCurrentThreadAllocatedBytes();
        for (int i = 0; i < trials; i++) {
          if (BigNatOps.tryRemEntry(f, a, wide)) {
            throw new AssertionError("accepted a wide divisor");
          }
        }
        long bytes = bean.getCurrentThreadAllocatedBytes() - start;
        if (round == 1) {
          check("wide divisor declines before copying payload", bytes < 64L * trials);
        }
      }
    }
    // (+) A logically one-limb frozen alias can have larger capacity.
    // Transferring its snapshot must leave the result and source independent.
    long[] words = {7L, 88L};
    ByteArray divisor = frozenTrimmed(words, 1);
    long[] before = words.clone();
    Fiber hit = fiber(2);
    check("trimmed divisor commits", BigNatOps.tryRemEntry(hit, a, divisor));
    check("divisor intact", Arrays.equals(words, before));
    words[0] = 9L;
    check("independent remainder", hit.r[0] instanceof ByteArray r
        && Arrays.equals(snapshot(r), new long[] {2L}) && hit.fuel == 0);
    // (-) The same logical width on a writable alias is still ineligible.
    refuseRem("thawed divisor", fiber(2), a, divisor.thaw());
  }

  public static void main(String[] args) {
    // (-) fastRuntime-false mode (no grant on this JVM): every entry declines pristine.
    if (!Boolean.getBoolean("ghcjvm.fastRuntime")
        && !Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      ByteArray okMode = canon(limbs(4, 61));
      refuseMul("slow mul", fiber(100000), okMode, 3L);
      refuseAdd("slow add", fiber(100000), okMode, okMode);
      refuseRem("slow rem", fiber(100000), canon(new long[] {100L}), canon(new long[] {7L}));
      if (failures != 0) { throw new AssertionError("BigNatEntryCheck: " + failures); }
      System.out.println("BigNatEntryCheck: all probes passed (fastRuntime-false mode)");
      return;
    }
    checkRemStorage();
    // (+) mulWord 257 limbs: general (n+1)-limb trimmed allocation charge.
    {
      long[] aw = limbs(257, 11); ByteArray a = canon(aw);
      long word = 0x9E3779B97F4A7C15L; Fiber f = fiber(100000);
      check("mul257 commits", BigNatOps.tryMulWordEntry(f, a, word));
      check("mul257 value", BigNatOps.toBigInteger((ByteArray) f.r[0])
          .equals(BigNatOps.toBigInteger(a).multiply(unsigned(word))));
      check("mul257 fuel", f.fuel == 100000L - 258L);
      check("mul257 counter", AllocationCounterOps.readCurrent(f)
          == -AllocationCharge.newByteArrayBytes(258L << 3));
      check("mul257 input unchanged", Arrays.equals(snapshot(a), aw));
      check("mul257 trimmed", BigNatOps.nLimbs((ByteArray) f.r[0]) == 258);
    }
    // (+) mulWord 1-limb overflow: 2-limb bigNatFromWord2 charge.
    {
      ByteArray a = canon(new long[] {-1L}); Fiber f = fiber(1000);
      check("mul1 commits", BigNatOps.tryMulWordEntry(f, a, 2L));
      check("mul1 value", BigNatOps.toBigInteger((ByteArray) f.r[0])
          .equals(unsigned(-1L).multiply(BigInteger.TWO)));
      check("mul1 counter", AllocationCounterOps.readCurrent(f)
          == -AllocationCharge.newByteArrayBytes(16L));
      check("mul1 fuel", f.fuel == 998L);
    }
    // (+) mulWord a==1 leg: bigNatFromWord# allocates exactly one limb.
    {
      Fiber f = fiber(1000);
      check("mulone commits", BigNatOps.tryMulWordEntry(f, canon(new long[] {1L}), 7L));
      check("mulone value", BigNatOps.toBigInteger((ByteArray) f.r[0])
          .equals(BigInteger.valueOf(7L)));
      check("mulone counter", AllocationCounterOps.readCurrent(f)
          == -AllocationCharge.newByteArrayBytes(8L));
      check("mulone fuel", f.fuel == 998L);
    }
    // (+) mulWord 1-limb high-zero: bigNatFromWord2# allocates one limb.
    {
      Fiber f = fiber(1000);
      check("multiny commits", BigNatOps.tryMulWordEntry(f, canon(new long[] {3L}), 5L));
      check("multiny value", BigNatOps.toBigInteger((ByteArray) f.r[0])
          .equals(BigInteger.valueOf(15L)));
      check("multiny counter", AllocationCounterOps.readCurrent(f)
          == -AllocationCharge.newByteArrayBytes(8L));
      check("multiny fuel", f.fuel == 998L);
      check("multiny trimmed", BigNatOps.nLimbs((ByteArray) f.r[0]) == 1);
    }
    // (-) mulWord degenerate shapes decline pristine (static zero / identity in production).
    {
      ByteArray a = canon(limbs(3, 5));
      refuseMul("mul word0", fiber(1000), a, 0L);
      refuseMul("mul word1", fiber(1000), a, 1L);
      refuseMul("mul zero operand", fiber(1000), new ByteArray(0), 7L);
      refuseMul("mul one by one", fiber(1000), canon(new long[] {1L}), 1L);
    }
    // (+) add 300+257 limbs: (max+1)-limb trimmed allocation charge.
    {
      ByteArray a = canon(limbs(300, 17)); ByteArray b = canon(limbs(257, 23));
      long[] aBefore = snapshot(a); long[] bBefore = snapshot(b);
      Fiber f = fiber(100000);
      check("add300 commits", BigNatOps.tryAddEntry(f, a, b));
      check("add300 value", BigNatOps.toBigInteger((ByteArray) f.r[0])
          .equals(BigNatOps.toBigInteger(a).add(BigNatOps.toBigInteger(b))));
      check("add300 counter", AllocationCounterOps.readCurrent(f)
          == -AllocationCharge.newByteArrayBytes(301L << 3));
      check("add300 fuel", f.fuel == 100000L - 301L);
      check("add300 inputs unchanged", Arrays.equals(snapshot(a), aBefore)
          && Arrays.equals(snapshot(b), bBefore));
    }
    // (+) add one limb + one equal limb: 2-limb allocation charged pre-trim,
    // with carry (result 2 limbs) and noncarry (result trimmed to 1 limb).
    {
      ByteArray top = canon(new long[] {0x8000000000000000L});
      Fiber carry = fiber(1000);
      check("add1carry commits", BigNatOps.tryAddEntry(carry, top, top));
      check("add1carry value", BigNatOps.toBigInteger((ByteArray) carry.r[0])
          .equals(unsigned(0x8000000000000000L).shiftLeft(1)));
      check("add1carry counter", AllocationCounterOps.readCurrent(carry)
          == -AllocationCharge.newByteArrayBytes(16L));
      check("add1carry fuel", carry.fuel == 998L);
      check("add1carry trimmed", BigNatOps.nLimbs((ByteArray) carry.r[0]) == 2);
      ByteArray five = canon(new long[] {5L});
      Fiber noCarry = fiber(1000);
      check("add1noncarry commits", BigNatOps.tryAddEntry(noCarry, five, five));
      check("add1noncarry value", BigNatOps.toBigInteger((ByteArray) noCarry.r[0])
          .equals(BigInteger.TEN));
      check("add1noncarry counter", AllocationCounterOps.readCurrent(noCarry)
          == -AllocationCharge.newByteArrayBytes(16L));
      check("add1noncarry fuel", noCarry.fuel == 998L);
      check("add1noncarry trimmed", BigNatOps.nLimbs((ByteArray) noCarry.r[0]) == 1);
    }
    // (-) add with a zero side declines pristine (production returns the other operand).
    {
      ByteArray b = canon(limbs(257, 23));
      refuseAdd("add zero left", fiber(1000), new ByteArray(0), b);
      refuseAdd("add zero right", fiber(1000), b, new ByteArray(0));
      refuseAdd("add both zero", fiber(1000), new ByteArray(0), new ByteArray(0));
    }
    // (-) malformed operands refuse pristine.
    {
      ByteArray ok = canon(limbs(4, 31));
      refuseMul("mul null fiber", null, ok, 3L);
      refuseMul("mul null operand", fiber(1000), null, 3L);
      refuseMul("mul non-bytearray", fiber(1000), "nope", 3L);
      refuseMul("mul boxed word", fiber(1000), Long.valueOf(3L), 3L);
      refuseAdd("add null right", fiber(1000), ok, null);
      refuseAdd("add non-bytearray", fiber(1000), ok, new Object());
      ByteArray pinned = new ByteArray(16, true);
      pinned.writeInt64(0, 5L); pinned.writeInt64(8, 7L);
      refuseMul("mul pinned storage", fiber(1000), pinned, 3L);
      ByteArray ragged = new ByteArray(12); ragged.writeInt64(0, 5L);
      refuseMul("mul ragged", fiber(1000), ragged, 3L);
      ByteArray padded = new ByteArray(16); padded.writeInt64(0, 5L);
      refuseMul("mul high-zero", fiber(1000), padded, 3L);
      refuseAdd("add high-zero", fiber(1000), ok, padded);
      ByteArray shrunk = canon(limbs(2, 37));
      shrunk.shrink(8);
      refuseMul("mul shrunk", fiber(1000), shrunk, 3L);
      refuseAdd("add shrunk", fiber(1000), ok, shrunk);
      refuseMul("mul oversize", fiber(100000), canon(limbs(1025, 41)), 3L);
      refuseAdd("add oversize", fiber(100000), canon(limbs(1025, 43)), ok);
    }
    // (-) fiber state refuses pristine: fuel, checking, limit, poll, async.
    {
      ByteArray ok = canon(limbs(10, 53));
      refuseMul("mul low fuel", fiber(5), ok, 3L);
      refuseAdd("add low fuel", fiber(10), ok, ok);
      refuseMul("mul checking", fiber(1000, true), ok, 3L);
      Fiber limit = fiber(1000); limit.allocLimitEnabled = true;
      refuseMul("mul alloc limit", limit, ok, 3L);
      Fiber poll = fiber(1000); poll.pollFlags = 1;
      refuseAdd("add poll", poll, ok, ok);
      Fiber delivering = fiber(1000); delivering.deliveringAsync = true;
      refuseMul("mul delivering", delivering, ok, 3L);
      Fiber stepping = fiber(1000); stepping.debugStepping = true;
      refuseMul("mul stepping", stepping, ok, 3L);
      refuseAdd("add stepping", stepping, ok, ok);
      Fiber sched = Fiber.newScheduledFiber(1000, 1000, false);
      check("mul unmounted scheduled refuses", !BigNatOps.tryMulWordEntry(sched, ok, 3L));
      check("mul unmounted scheduled fuel", sched.fuel == 1000L);
      check("add unmounted scheduled refuses", !BigNatOps.tryAddEntry(sched, ok, ok));
      check("add unmounted scheduled fuel", sched.fuel == 1000L);
    }
    // (+) exact fuel exhaustion commits to zero; one unit short refuses.
    // (+) 1024-limb cap commits (1025 refuses above).
    {
      ByteArray ten = canon(limbs(10, 59));
      refuseMul("mul fuel cost-1", fiber(10), ten, 3L);
      Fiber exact = fiber(11);
      check("mul fuel exact commits", BigNatOps.tryMulWordEntry(exact, ten, 3L));
      check("mul fuel exact zero", exact.fuel == 0L);
      refuseAdd("add fuel cost-1", fiber(10), ten, ten);
      Fiber exactAdd = fiber(11);
      check("add fuel exact commits", BigNatOps.tryAddEntry(exactAdd, ten, ten));
      check("add fuel exact zero", exactAdd.fuel == 0L);
      ByteArray cap = canon(limbs(1024, 67));
      long word = 0x9E3779B97F4A7C15L;
      Fiber capMul = fiber(100000);
      check("mul1024 commits", BigNatOps.tryMulWordEntry(capMul, cap, word));
      check("mul1024 value", BigNatOps.toBigInteger((ByteArray) capMul.r[0])
          .equals(BigNatOps.toBigInteger(cap).multiply(unsigned(word))));
      check("mul1024 counter", AllocationCounterOps.readCurrent(capMul)
          == -AllocationCharge.newByteArrayBytes(1025L << 3));
      check("mul1024 fuel", capMul.fuel == 100000L - 1025L);
      Fiber capAdd = fiber(100000);
      check("add1024 commits", BigNatOps.tryAddEntry(capAdd, cap, cap));
      check("add1024 value", BigNatOps.toBigInteger((ByteArray) capAdd.r[0])
          .equals(BigNatOps.toBigInteger(cap).shiftLeft(1)));
      check("add1024 counter", AllocationCounterOps.readCurrent(capAdd)
          == -AllocationCharge.newByteArrayBytes(1025L << 3));
      check("add1024 fuel", capAdd.fuel == 100000L - 1025L);
    }
    // (+) regression: the shrink above invalidates SP_NO_PIN_OR_SHRINK
    // JVM-wide. A virgin operand must stay admissible afterwards: a
    // pristine low-fuel refusal installs no monitor, and the same array
    // then commits repeatedly (pre-fix, the canonical fallback's length()
    // installed the monitor and every later call read it as pinned).
    {
      ByteArray virgin = canon(limbs(10, 71));
      check("post-shrink virgin unmonitored", !virgin.isPinnedPlain());
      refuseMul("mul post-shrink fuel cost-1", fiber(10), virgin, 3L);
      check("mul post-shrink refusal installs no monitor", !virgin.isPinnedPlain());
      Fiber f = fiber(1000);
      check("mul post-shrink virgin commits", BigNatOps.tryMulWordEntry(f, virgin, 3L));
      check("mul post-shrink virgin value",
          BigNatOps.toBigInteger((ByteArray) f.r[0])
              .equals(BigNatOps.toBigInteger(virgin).multiply(BigInteger.valueOf(3L))));
      check("mul post-shrink virgin fuel", f.fuel == 1000L - 11L);
      Fiber again = fiber(1000);
      check("mul post-shrink virgin repeat commits",
          BigNatOps.tryMulWordEntry(again, virgin, 3L));
      check("mul post-shrink virgin repeat value",
          BigNatOps.toBigInteger((ByteArray) again.r[0])
              .equals(BigNatOps.toBigInteger((ByteArray) f.r[0])));
      check("mul post-shrink virgin input unchanged",
          Arrays.equals(snapshot(virgin), limbs(10, 71)));
      Fiber add = fiber(1000);
      check("add post-shrink virgin commits", BigNatOps.tryAddEntry(add, virgin, virgin));
      check("add post-shrink virgin value",
          BigNatOps.toBigInteger((ByteArray) add.r[0])
              .equals(BigNatOps.toBigInteger(virgin).shiftLeft(1)));
      check("add post-shrink virgin fuel", add.fuel == 1000L - 11L);
    }
    // (+) monitor-touched-but-never-pinned operands commit repeatedly.
    {
      ByteArray mon = canon(limbs(6, 73));
      // Take the owner's monitor explicitly. A length query can now
      // return the immutable capacity without installing the monitor.
      check("monitor copy", Arrays.equals(snapshot(mon.freezeCopy()), limbs(6, 73)));
      check("monitor length", mon.length() == 48);
      check("monitor-touched flagged", mon.isPinnedPlain());
      Fiber f = fiber(1000);
      check("mul monitor-touched commits", BigNatOps.tryMulWordEntry(f, mon, 5L));
      check("mul monitor-touched value",
          BigNatOps.toBigInteger((ByteArray) f.r[0])
              .equals(BigNatOps.toBigInteger(mon).multiply(BigInteger.valueOf(5L))));
      Fiber again = fiber(1000);
      check("mul monitor-touched repeat commits", BigNatOps.tryMulWordEntry(again, mon, 5L));
      check("mul monitor-touched repeat value",
          BigNatOps.toBigInteger((ByteArray) again.r[0])
              .equals(BigNatOps.toBigInteger((ByteArray) f.r[0])));
      Fiber add = fiber(1000);
      check("add monitor-touched commits", BigNatOps.tryAddEntry(add, mon, mon));
      check("add monitor-touched value",
          BigNatOps.toBigInteger((ByteArray) add.r[0])
              .equals(BigNatOps.toBigInteger(mon).shiftLeft(1)));
      check("monitor-touched input unchanged", Arrays.equals(snapshot(mon), limbs(6, 73)));
    }
    // (+) a frozen alias over its full-capacity owner is a read-only
    // BigNat# shape and commits beside the owner itself.
    {
      ByteArray owner = canon(limbs(8, 79));
      ByteArray frozen = owner.freeze();
      Fiber f = fiber(1000);
      check("mul frozen alias commits", BigNatOps.tryMulWordEntry(f, frozen, 3L));
      check("mul frozen alias value",
          BigNatOps.toBigInteger((ByteArray) f.r[0])
              .equals(BigNatOps.toBigInteger(owner).multiply(BigInteger.valueOf(3L))));
      Fiber add = fiber(1000);
      check("add frozen alias commits", BigNatOps.tryAddEntry(add, frozen, owner));
      check("add frozen alias value",
          BigNatOps.toBigInteger((ByteArray) add.r[0])
              .equals(BigNatOps.toBigInteger(owner).shiftLeft(1)));
    }
    // (-) refusals after SP invalidation stay pristine and install no
    // monitor on virgin operands; real pinned storage still refuses.
    {
      ByteArray highZero = ByteArray.wrapWords(new long[] {5L, 0L}, 16);
      refuseMul("mul post-shrink high-zero", fiber(1000), highZero, 3L);
      check("high-zero refusal installs no monitor", !highZero.isPinnedPlain());
      ByteArray ragged = new ByteArray(12);
      refuseMul("mul post-shrink ragged", fiber(1000), ragged, 3L);
      check("ragged refusal installs no monitor", !ragged.isPinnedPlain());
      ByteArray pinned = new ByteArray(16, true);
      pinned.writeInt64(0, 5L); pinned.writeInt64(8, 7L);
      refuseMul("mul post-shrink pinned", fiber(1000), pinned, 3L);
      refuseAdd("add post-shrink pinned", fiber(1000), pinned, canon(limbs(2, 83)));
    }
    // Frozen leg regression (+): pre-fix every shape below refused (wide
    // frozen operands over the 1024 cap; shrink-trimmed frozen prefixes
    // fail the exact-capacity view), so each commit-assert fails first.
    // (+) mulWord virgin frozen wide (1690 limbs, the measured typical width).
    {
      long[] aw = limbs(1690, 101); ByteArray a = frozenWide(aw);
      long word = 0x9E3779B97F4A7C15L; Fiber f = fiber(100000);
      check("mul frozen1690 commits", BigNatOps.tryMulWordEntry(f, a, word));
      check("mul frozen1690 value", BigNatOps.toBigInteger((ByteArray) f.r[0])
          .equals(oracle(aw).multiply(unsigned(word))));
      check("mul frozen1690 fuel", f.fuel == 100000L - 1691L);
      check("mul frozen1690 counter", AllocationCounterOps.readCurrent(f)
          == -AllocationCharge.newByteArrayBytes(1691L << 3));
      check("mul frozen1690 result frozen", ((ByteArray) f.r[0]).isFrozen());
      check("mul frozen1690 input unchanged", Arrays.equals(snapshot(a), aw));
      ByteArray mid = (ByteArray) f.r[0]; Fiber again = fiber(100000);
      check("mul frozen1690 chained commits", BigNatOps.tryMulWordEntry(again, mid, word));
      check("mul frozen1690 chained value", BigNatOps.toBigInteger((ByteArray) again.r[0])
          .equals(oracle(aw).multiply(unsigned(word)).multiply(unsigned(word))));
    }
    // (+) mulWord frozen one-limb-trimmed (cap 1026, logical 1025), carry out.
    {
      long[] aw = limbs(1026, 103); aw[1024] = -1L;
      ByteArray a = frozenTrimmed(aw, 1025);
      Fiber f = fiber(100000);
      check("mul frozen-trimmed commits", BigNatOps.tryMulWordEntry(f, a, -1L));
      check("mul frozen-trimmed value", BigNatOps.toBigInteger((ByteArray) f.r[0])
          .equals(oracle(Arrays.copyOf(aw, 1025)).multiply(unsigned(-1L))));
      check("mul frozen-trimmed fuel", f.fuel == 100000L - 1026L);
      check("mul frozen-trimmed counter", AllocationCounterOps.readCurrent(f)
          == -AllocationCharge.newByteArrayBytes(1026L << 3));
      check("mul frozen-trimmed result frozen", ((ByteArray) f.r[0]).isFrozen());
      check("mul frozen-trimmed limbs", BigNatOps.nLimbs((ByteArray) f.r[0]) == 1026);
      check("mul frozen-trimmed prefix unchanged",
          Arrays.equals(snapshot(a), Arrays.copyOf(aw, 1025)));
      Fiber exact = fiber(1026);
      check("mul frozen-trimmed exact fuel commits",
          BigNatOps.tryMulWordEntry(exact, a, 3L));
      check("mul frozen-trimmed exact fuel zero", exact.fuel == 0L);
      refuseMul("mul frozen-trimmed fuel cost-1", fiber(1025), a, 3L);
    }
    // (+) add virgin frozen wide + frozen-trimmed carry / trimmed-result legs.
    {
      long[] aw = limbs(1500, 107); long[] bw = limbs(1500, 109);
      ByteArray a = frozenWide(aw); ByteArray b = frozenWide(bw);
      Fiber f = fiber(100000);
      check("add frozen1500 commits", BigNatOps.tryAddEntry(f, a, b));
      check("add frozen1500 value", BigNatOps.toBigInteger((ByteArray) f.r[0])
          .equals(oracle(aw).add(oracle(bw))));
      check("add frozen1500 fuel", f.fuel == 100000L - 1501L);
      check("add frozen1500 counter", AllocationCounterOps.readCurrent(f)
          == -AllocationCharge.newByteArrayBytes(1501L << 3));
      check("add frozen1500 result frozen", ((ByteArray) f.r[0]).isFrozen());
      check("add frozen1500 inputs unchanged",
          Arrays.equals(snapshot(a), aw) && Arrays.equals(snapshot(b), bw));
      long[] at = limbs(1026, 113); at[1024] = -1L;
      long[] bt = limbs(1026, 127); bt[1024] = -1L;
      ByteArray ta = frozenTrimmed(at, 1025); ByteArray tb = frozenTrimmed(bt, 1025);
      Fiber carry = fiber(100000);
      check("add frozen-trimmed carry commits", BigNatOps.tryAddEntry(carry, ta, tb));
      BigInteger sum = oracle(Arrays.copyOf(at, 1025)).add(oracle(Arrays.copyOf(bt, 1025)));
      check("add frozen-trimmed carry value",
          BigNatOps.toBigInteger((ByteArray) carry.r[0]).equals(sum));
      check("add frozen-trimmed carry fuel", carry.fuel == 100000L - 1026L);
      check("add frozen-trimmed carry counter", AllocationCounterOps.readCurrent(carry)
          == -AllocationCharge.newByteArrayBytes(1026L << 3));
      long[] an = limbs(1026, 131); an[1024] = 0x4000000000000000L | 7L;
      long[] bn = limbs(1026, 137); bn[1024] = 0x4000000000000000L | 11L;
      ByteArray na = frozenTrimmed(an, 1025); ByteArray nb = frozenTrimmed(bn, 1025);
      Fiber nocarry = fiber(100000);
      check("add frozen-trimmed commits", BigNatOps.tryAddEntry(nocarry, na, nb));
      BigInteger nsum = oracle(Arrays.copyOf(an, 1025)).add(oracle(Arrays.copyOf(bn, 1025)));
      check("add frozen-trimmed value", BigNatOps.toBigInteger((ByteArray) nocarry.r[0])
          .equals(nsum));
      check("add frozen-trimmed counter", AllocationCounterOps.readCurrent(nocarry)
          == -AllocationCharge.newByteArrayBytes(1026L << 3));
      check("add frozen-trimmed trimmed",
          BigNatOps.nLimbs((ByteArray) nocarry.r[0]) == (nsum.bitLength() + 63) / 64);
      Fiber mixed = fiber(100000);
      check("add frozen-wide plus small commits",
          BigNatOps.tryAddEntry(mixed, frozenWide(limbs(1200, 139)), canon(limbs(3, 149))));
      check("add frozen-wide plus small value",
          BigNatOps.toBigInteger((ByteArray) mixed.r[0])
              .equals(oracle(limbs(1200, 139)).add(oracle(limbs(3, 149)))));
      check("add frozen-wide plus small fuel", mixed.fuel == 100000L - 1201L);
    }
    // (+) frozen cap boundary commits; one limb over refuses below.
    {
      long[] aw = limbs(8192, 151); ByteArray a = frozenWide(aw);
      Fiber f = fiber(100000);
      check("mul frozen8192 commits", BigNatOps.tryMulWordEntry(f, a, 3L));
      check("mul frozen8192 value", BigNatOps.toBigInteger((ByteArray) f.r[0])
          .equals(oracle(aw).multiply(BigInteger.valueOf(3L))));
      check("mul frozen8192 fuel", f.fuel == 100000L - 8193L);
      check("mul frozen8192 counter", AllocationCounterOps.readCurrent(f)
          == -AllocationCharge.newByteArrayBytes(8193L << 3));
    }
    // (-) frozen-leg refusals stay pristine.
    {
      long[] hz = limbs(1201, 157); hz[1199] = 0L;
      ByteArray highZero = frozenTrimmed(hz, 1200);
      refuseMul("mul frozen high-zero", fiber(100000), highZero, 3L);
      refuseAdd("add frozen high-zero", fiber(100000), highZero, frozenWide(limbs(1200, 163)));
      long[] uw = limbs(2000, 167);
      ByteArray unfrozenTrimmed = ByteArray.wrapWords(uw, 2000 << 3);
      unfrozenTrimmed.shrink(1500 << 3);
      refuseMul("mul unfrozen-trimmed wide", fiber(100000), unfrozenTrimmed, 3L);
      refuseAdd("add unfrozen-trimmed wide", fiber(100000), unfrozenTrimmed, canon(limbs(2, 173)));
      refuseMul("mul thawed wide", fiber(100000), frozenWide(limbs(1200, 179)).thaw(), 3L);
      ByteArray pinned = new ByteArray(1200 << 3, true);
      long[] pw = limbs(1200, 181);
      for (int i = 0; i < pw.length; i++) { pinned.writeInt64(i << 3, pw[i]); }
      refuseMul("mul frozen pinned wide", fiber(100000), pinned.freeze(), 3L);
      refuseAdd("add frozen pinned wide", fiber(100000), pinned.freeze(), canon(limbs(2, 191)));
      ByteArray over = frozenWide(limbs(8193, 193));
      refuseMul("mul frozen over cap", fiber(1000000), over, 3L);
      refuseAdd("add frozen over cap", fiber(1000000), over, over);
      ByteArray wide = frozenWide(limbs(1690, 197));
      refuseMul("mul frozen low fuel", fiber(1690), wide, 3L);
      refuseAdd("add frozen low fuel", fiber(1690), wide, wide);
      Fiber poll = fiber(100000); poll.pollFlags = 1;
      refuseMul("mul frozen poll", poll, wide, 3L);
      refuseAdd("add frozen poll", poll, wide, wide);
      refuseMul("mul frozen checking", fiber(100000, true), wide, 3L);
      refuseMul("mul frozen word0", fiber(100000), wide, 0L);
      refuseMul("mul frozen word1", fiber(100000), wide, 1L);
      ByteArray zero = new ByteArray(0).freeze();
      refuseAdd("add frozen zero left", fiber(100000), zero, wide);
      refuseAdd("add frozen zero right", fiber(100000), wide, zero);
      check("frozen refusals input unchanged", Arrays.equals(snapshot(wide), limbs(1690, 197)));
    }
    // Snapshot independence regression (+/-): pre-fix the frozen leg held
    // the live backing, so owner shrink/mutation after admission tore the
    // operand. A monitor-leg snapshot (frozen trimmed over a shrunk owner)
    // must not move when the owner later shrinks again and is mutated via
    // the owner and a thawed alias; entries afterwards commit exactly the
    // then-current logical limbs.
    {
      long[] capW = limbs(8, 211);
      capW[2] = 0x8000000000000000L | 211L;
      ByteArray owner1 = ByteArray.wrapWords(capW, capW.length << 3);
      ByteArray frozen1 = owner1.freeze();
      owner1.shrink(3 << 3);
      long[] prefix3 = Arrays.copyOf(capW, 3);
      long[] snap = frozen1.bigNatLimbSnapshotOrNull(1024, 8192);
      check("snapshot trimmed admits", snap != null && Arrays.equals(snap, prefix3));
      owner1.writeInt64(0, 0x1122334455667787L);
      frozen1.thaw().writeInt64(8, 777L);
      check("snapshot independent of owner+thaw writes", Arrays.equals(snap, prefix3));
      long[] cur3 = snapshot(frozen1);
      Fiber mutMul = fiber(1000);
      check("mul mutated frozen commits", BigNatOps.tryMulWordEntry(mutMul, frozen1, 3L));
      check("mul mutated frozen value", BigNatOps.toBigInteger((ByteArray) mutMul.r[0])
          .equals(oracle(cur3).multiply(BigInteger.valueOf(3L))));
      check("mul mutated frozen fuel", mutMul.fuel == 1000L - 4L);
      long[] snap2 = frozen1.bigNatLimbSnapshotOrNull(1024, 8192);
      owner1.shrink(2 << 3);
      owner1.writeInt64(0, 99L);
      check("snapshot independent of second shrink+write", Arrays.equals(snap2, cur3));
      Fiber shrunkMul = fiber(1000);
      check("mul re-shrunk frozen commits", BigNatOps.tryMulWordEntry(shrunkMul, frozen1, 3L));
      check("mul re-shrunk frozen value", BigNatOps.toBigInteger((ByteArray) shrunkMul.r[0])
          .equals(oracle(new long[] {99L, 777L}).multiply(BigInteger.valueOf(3L))));
      check("mul re-shrunk frozen fuel", shrunkMul.fuel == 1000L - 3L);
      refuseMul("mul mutated frozen low fuel", fiber(2), frozen1, 3L);
      check("mutated frozen refusal input unchanged",
          Arrays.equals(snapshot(frozen1), new long[] {99L, 777L}));
      // Virgin-leg independence: snapshot, then owner write; old copy stays.
      long[] vw = limbs(4, 223);
      long[] vwBefore = vw.clone();
      ByteArray virgin1 = canon(vw);
      long[] vsnap = virgin1.bigNatLimbSnapshotOrNull(1024, 8192);
      virgin1.writeInt64(0, 4242L);
      check("virgin snapshot independent of owner write", Arrays.equals(vsnap, vwBefore));
      long[] vcur = vwBefore.clone(); vcur[0] = 4242L;
      Fiber vAdd = fiber(1000);
      check("add mutated virgin commits", BigNatOps.tryAddEntry(vAdd, virgin1, virgin1));
      check("add mutated virgin value", BigNatOps.toBigInteger((ByteArray) vAdd.r[0])
          .equals(oracle(vcur).shiftLeft(1)));
      // (-) snapshot refusals are null (nothing admitted, nothing allocated
      // observable) and the corresponding entries refuse pristine above.
      check("snapshot thawed refuses",
          frozen1.thaw().bigNatLimbSnapshotOrNull(1024, 8192) == null);
      check("snapshot unfrozen shrunk owner refuses",
          owner1.bigNatLimbSnapshotOrNull(1024, 8192) == null);
      check("snapshot over ordinary cap refuses",
          canon(limbs(1025, 227)).bigNatLimbSnapshotOrNull(1024, 8192) == null);
      check("snapshot over frozen cap refuses",
          frozenWide(limbs(8193, 229)).bigNatLimbSnapshotOrNull(1024, 8192) == null);
      ByteArray hzOwner = ByteArray.wrapWords(new long[] {5L, 0L, 9L}, 24);
      ByteArray hzFrozen = hzOwner.freeze();
      hzOwner.shrink(16);
      check("snapshot frozen high-zero refuses",
          hzFrozen.bigNatLimbSnapshotOrNull(1024, 8192) == null);
    }
    // In-place snapshot triad (+/-): the entries compute inside the
    // private snapshot (add: the longer snapshot) and grow a final
    // buffer only on a closing carry. Bit-identical obligations: exact
    // values/charges/fuel at chunk-crossing widths in both carry
    // outcomes, arguments unchanged as guests, results independent of
    // later guest writes (no alias to guest memory), same-object add
    // operands exact, and every decline below leaves inputs untouched.
    {
      long[] small600 = new long[600];
      Arrays.fill(small600, 0x100000000L);
      small600[599] = 0x100000001L;
      long[] small257 = new long[257];
      Arrays.fill(small257, 0x200000000L);
      small257[256] = 0x200000002L;
      // (+) mulWord no closing carry across the 512-limb chunk: result
      // packs the snapshot at 600 limbs, charged the pinned (n+1) size.
      ByteArray a600 = canon(small600.clone());
      Fiber mnc = fiber(100000);
      check("mul600 nocarry commits", BigNatOps.tryMulWordEntry(mnc, a600, 3L));
      check("mul600 nocarry value", BigNatOps.toBigInteger((ByteArray) mnc.r[0])
          .equals(oracle(small600).multiply(BigInteger.valueOf(3L))));
      check("mul600 nocarry trimmed", BigNatOps.nLimbs((ByteArray) mnc.r[0]) == 600);
      check("mul600 nocarry counter", AllocationCounterOps.readCurrent(mnc)
          == -AllocationCharge.newByteArrayBytes(601L << 3));
      check("mul600 nocarry fuel", mnc.fuel == 100000L - 601L);
      check("mul600 nocarry input unchanged", Arrays.equals(snapshot(a600), small600));
      check("mul600 nocarry result not guest", mnc.r[0] != a600);
      BigInteger mncVal = BigNatOps.toBigInteger((ByteArray) mnc.r[0]);
      a600.writeInt64(0, 777L);
      check("mul600 nocarry result independent of guest write",
          BigNatOps.toBigInteger((ByteArray) mnc.r[0]).equals(mncVal));
      long[] mutated600 = small600.clone();
      mutated600[0] = 777L;
      Fiber mAgain = fiber(100000);
      check("mul600 mutated commits", BigNatOps.tryMulWordEntry(mAgain, a600, 3L));
      check("mul600 mutated value", BigNatOps.toBigInteger((ByteArray) mAgain.r[0])
          .equals(oracle(mutated600).multiply(BigInteger.valueOf(3L))));
      // (+) mulWord closing carry across the chunk: grown (n+1) result.
      long[] allOnes = new long[600];
      Arrays.fill(allOnes, -1L);
      ByteArray ones = canon(allOnes.clone());
      Fiber mc = fiber(100000);
      check("mul600 carry commits", BigNatOps.tryMulWordEntry(mc, ones, 3L));
      check("mul600 carry value", BigNatOps.toBigInteger((ByteArray) mc.r[0])
          .equals(oracle(allOnes).multiply(BigInteger.valueOf(3L))));
      check("mul600 carry trimmed", BigNatOps.nLimbs((ByteArray) mc.r[0]) == 601);
      check("mul600 carry counter", AllocationCounterOps.readCurrent(mc)
          == -AllocationCharge.newByteArrayBytes(601L << 3));
      check("mul600 carry fuel", mc.fuel == 100000L - 601L);
      check("mul600 carry input unchanged", Arrays.equals(snapshot(ones), allOnes));
      // (+) add longer/shorter both orders, no closing carry: 600 limbs.
      ByteArray long600 = canon(small600.clone());
      ByteArray short257 = canon(small257.clone());
      BigInteger sumSmall = oracle(small600).add(oracle(small257));
      Fiber addLs = fiber(100000);
      check("add600-257 commits", BigNatOps.tryAddEntry(addLs, long600, short257));
      check("add600-257 value", BigNatOps.toBigInteger((ByteArray) addLs.r[0]).equals(sumSmall));
      check("add600-257 trimmed", BigNatOps.nLimbs((ByteArray) addLs.r[0]) == 600);
      check("add600-257 counter", AllocationCounterOps.readCurrent(addLs)
          == -AllocationCharge.newByteArrayBytes(601L << 3));
      check("add600-257 fuel", addLs.fuel == 100000L - 601L);
      check("add600-257 inputs unchanged", Arrays.equals(snapshot(long600), small600)
          && Arrays.equals(snapshot(short257), small257));
      Fiber addSl = fiber(100000);
      check("add257-600 commits", BigNatOps.tryAddEntry(addSl, short257, long600));
      check("add257-600 value", BigNatOps.toBigInteger((ByteArray) addSl.r[0]).equals(sumSmall));
      check("add257-600 trimmed", BigNatOps.nLimbs((ByteArray) addSl.r[0]) == 600);
      check("add257-600 inputs unchanged", Arrays.equals(snapshot(long600), small600)
          && Arrays.equals(snapshot(short257), small257));
      BigInteger addVal = BigNatOps.toBigInteger((ByteArray) addSl.r[0]);
      long600.writeInt64(592, 99L);
      check("add257-600 result independent of guest write",
          BigNatOps.toBigInteger((ByteArray) addSl.r[0]).equals(addVal));
      // (+) add same guest object on both sides at chunk-crossing width:
      // two distinct snapshots, the untouched one must read originals.
      ByteArray sameObj = canon(limbs(600, 241));
      long[] sameBefore = snapshot(sameObj);
      Fiber sameAdd = fiber(100000);
      check("add same-object commits", BigNatOps.tryAddEntry(sameAdd, sameObj, sameObj));
      check("add same-object value", BigNatOps.toBigInteger((ByteArray) sameAdd.r[0])
          .equals(oracle(sameBefore).shiftLeft(1)));
      check("add same-object fuel", sameAdd.fuel == 100000L - 601L);
      check("add same-object input unchanged", Arrays.equals(snapshot(sameObj), sameBefore));
      check("add same-object result not guest", sameAdd.r[0] != sameObj);
      // (+) add closing carry: grown (max+1) result, inputs unchanged.
      ByteArray onesA = canon(allOnes.clone());
      ByteArray onesB = canon(allOnes.clone());
      Fiber addCarry = fiber(100000);
      check("add600 carry commits", BigNatOps.tryAddEntry(addCarry, onesA, onesB));
      check("add600 carry value", BigNatOps.toBigInteger((ByteArray) addCarry.r[0])
          .equals(oracle(allOnes).shiftLeft(1)));
      check("add600 carry trimmed", BigNatOps.nLimbs((ByteArray) addCarry.r[0]) == 601);
      check("add600 carry inputs unchanged", Arrays.equals(snapshot(onesA), allOnes)
          && Arrays.equals(snapshot(onesB), allOnes));
      // (-) declines on the in-place shapes: pristine fiber and inputs.
      ByteArray decl = canon(small600.clone());
      refuseMul("mul600 low fuel", fiber(600), decl, 3L);
      refuseMul("mul600 word0", fiber(100000), decl, 0L);
      Fiber poll600 = fiber(100000);
      poll600.pollFlags = 1;
      refuseAdd("add600 poll", poll600, decl, canon(small257.clone()));
      refuseAdd("add600 low fuel", fiber(600), decl, canon(small257.clone()));
      Fiber limit600 = fiber(100000);
      limit600.allocLimitEnabled = true;
      refuseMul("mul600 alloc limit", limit600, decl, 3L);
      check("declined inputs unchanged", Arrays.equals(snapshot(decl), small600));
    }
    // Rem triad (+): one-limb divisor > 1, 1/2-limb dividend > divisor,
    // nonzero remainder. Regression: the pinned one-limb branch makes
    // exactly one 8-byte allocation at both widths (the two-buffer
    // charge belongs to the multi-limb branch only); fuel stays n+1.
    {
      ByteArray a1 = canon(new long[] {100L}); ByteArray b1 = canon(new long[] {7L});
      Fiber f1 = fiber(1000);
      check("rem1x1 commits", BigNatOps.tryRemEntry(f1, a1, b1));
      check("rem1x1 value", BigNatOps.toBigInteger((ByteArray) f1.r[0])
          .equals(BigInteger.valueOf(100L).remainder(BigInteger.valueOf(7L))));
      check("rem1x1 trimmed", BigNatOps.nLimbs((ByteArray) f1.r[0]) == 1);
      check("rem1x1 counter", AllocationCounterOps.readCurrent(f1)
          == -AllocationCharge.newByteArrayBytes(8L));
      check("rem1x1 fuel", f1.fuel == 998L);
      check("rem1x1 inputs unchanged", Arrays.equals(snapshot(a1), new long[] {100L})
          && Arrays.equals(snapshot(b1), new long[] {7L}));
      check("rem1x1 result not alias", f1.r[0] != a1 && f1.r[0] != b1);
      BigInteger kept = BigNatOps.toBigInteger((ByteArray) f1.r[0]);
      a1.writeInt64(0, 55L);
      check("rem1x1 result independent of guest write",
          BigNatOps.toBigInteger((ByteArray) f1.r[0]).equals(kept));
      long[] aw2 = {-1L, 3L};
      ByteArray a2 = canon(aw2); ByteArray b2 = canon(new long[] {10L});
      Fiber f2 = fiber(1000);
      check("rem2x1 commits", BigNatOps.tryRemEntry(f2, a2, b2));
      check("rem2x1 value", BigNatOps.toBigInteger((ByteArray) f2.r[0])
          .equals(oracle(aw2).remainder(BigInteger.TEN)));
      check("rem2x1 counter", AllocationCounterOps.readCurrent(f2)
          == -AllocationCharge.newByteArrayBytes(8L));
      check("rem2x1 fuel", f2.fuel == 997L);
      check("rem2x1 input unchanged", Arrays.equals(snapshot(a2), aw2));
      long[] aw3 = {5L, 0x8000000000000000L};
      Fiber f3 = fiber(3);
      check("rem2xmax commits exact fuel", BigNatOps.tryRemEntry(f3, canon(aw3), canon(new long[] {-1L})));
      check("rem2xmax value", BigNatOps.toBigInteger((ByteArray) f3.r[0])
          .equals(oracle(aw3).remainder(unsigned(-1L))));
      check("rem2xmax fuel zero", f3.fuel == 0L);
      check("rem2xmax counter", AllocationCounterOps.readCurrent(f3)
          == -AllocationCharge.newByteArrayBytes(8L));
      Fiber frozen = fiber(1000);
      check("rem frozen dividend commits",
          BigNatOps.tryRemEntry(frozen, frozenWide(aw2), canon(new long[] {10L})));
      check("rem frozen dividend value", BigNatOps.toBigInteger((ByteArray) frozen.r[0])
          .equals(oracle(aw2).remainder(BigInteger.TEN)));
      check("rem frozen dividend counter", AllocationCounterOps.readCurrent(frozen)
          == -AllocationCharge.newByteArrayBytes(8L));
    }
    // Rem regression (-): alias/zero/divisor-1 shapes the plain body
    // answers by identity or bigNatZero must decline pristine, never
    // commit an alias or the shared zero.
    {
      ByteArray hundred = canon(new long[] {100L});
      refuseRem("rem divisor 1", fiber(1000), hundred, canon(new long[] {1L}));
      refuseRem("rem equal", fiber(1000), canon(new long[] {7L}), canon(new long[] {7L}));
      refuseRem("rem same object", fiber(1000), hundred, hundred);
      refuseRem("rem dividend less", fiber(1000), canon(new long[] {3L}), canon(new long[] {7L}));
      refuseRem("rem dividend less unsigned",
          fiber(1000), canon(new long[] {0x8000000000000000L}), canon(new long[] {-1L}));
      refuseRem("rem zero remainder 1x1", fiber(1000), canon(new long[] {14L}), canon(new long[] {7L}));
      refuseRem("rem zero remainder 2x1",
          fiber(1000), canon(new long[] {10L, 1L}), canon(new long[] {2L}));
      refuseRem("rem zero dividend", fiber(1000), new ByteArray(0), canon(new long[] {7L}));
      refuseRem("rem empty divisor", fiber(1000), hundred, new ByteArray(0));
      refuseRem("rem zero divisor limb", fiber(1000), hundred, canon(new long[] {0L}));
      refuseRem("rem three-limb dividend", fiber(1000), canon(limbs(3, 239)), canon(new long[] {7L}));
      refuseRem("rem two-limb divisor", fiber(1000), canon(limbs(2, 241)), canon(new long[] {7L, 1L}));
      refuseRem("rem wide dividend two-limb divisor", fiber(1000),
          canon(limbs(300, 239)), canon(new long[] {7L, 1L}));
      refuseRem("rem high-zero dividend",
          fiber(1000), ByteArray.wrapWords(new long[] {100L, 0L}, 16), canon(new long[] {7L}));
      refuseRem("rem high-zero divisor",
          fiber(1000), hundred, ByteArray.wrapWords(new long[] {7L, 0L}, 16));
      refuseRem("rem null fiber", null, hundred, canon(new long[] {7L}));
      refuseRem("rem null right", fiber(1000), hundred, null);
      refuseRem("rem non-bytearray", fiber(1000), hundred, new Object());
      ByteArray pinned = new ByteArray(8, true); pinned.writeInt64(0, 7L);
      refuseRem("rem pinned divisor", fiber(1000), hundred, pinned);
      refuseRem("rem fuel cost-1 1x1", fiber(1), hundred, canon(new long[] {7L}));
      refuseRem("rem fuel cost-1 2x1", fiber(2), canon(new long[] {-1L, 3L}), canon(new long[] {10L}));
      Fiber limit = fiber(1000); limit.allocLimitEnabled = true;
      refuseRem("rem alloc limit", limit, hundred, canon(new long[] {7L}));
      Fiber poll = fiber(1000); poll.pollFlags = 1;
      refuseRem("rem poll", poll, hundred, canon(new long[] {7L}));
      refuseRem("rem checking", fiber(1000, true), hundred, canon(new long[] {7L}));
      check("rem refusals input unchanged", Arrays.equals(snapshot(hundred), new long[] {100L}));
    }
    if (failures != 0) {
      throw new AssertionError("BigNatEntryCheck: " + failures + " failure(s)");
    }
    System.out.println("BigNatEntryCheck: all probes passed");
  }
}
