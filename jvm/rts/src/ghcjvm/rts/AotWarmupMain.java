// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.Map;

/**
 * RTS + {@code boot-archive} training entrypoint for JDK 25 Project Leyden
 * (JEP 483/514/515) shared {@code -XX:AOTCache} builds (Wave 19-5).
 *
 * <p>A Leyden training run executes this main instead of the user program:
 * {@code java -XX:AOTMode=record -XX:AOTConfiguration=<out>.aotconf
 * -cp <shared-rts-boot.jar> ghcjvm.rts.AotWarmupMain [--expect-boot]} (and
 * the same with {@code -XX:AOTMode=create -XX:AOTCache=<out>.aot}).
 * The class lives in the RTS, so it is on the recorded {@code -cp} prefix;
 * downstream programs then run with the appended prefix
 * ({@code -cp <shared-rts-boot.jar>:<program.jar> -Dghcjvm.app.jar=<program.jar>
 * ghcjvm.rts.JarMain}), which HotSpot maps against the same cache with zero
 * per-program training overhead.
 *
 * <p>Training turn (deterministic, side-effect free, well under 200&nbsp;ms
 * of in-JVM work excluding JVM startup):
 * <ol>
 *   <li>RTS bootstrap: {@link RtsSwitchPoints} predicates, a
 *       {@link Capability}, a single-capability {@link Scheduler} (kept
 *       below the second-capability invalidation threshold), and one
 *       block-recursive {@link Dispatcher} turn over a {@link Fiber}.</li>
 *   <li>Closure lanes: {@link Con} ({@code of0}/{@code ofWord1}/{@code
 *       boxInt}/{@code boxChar}), {@link Thunk}, {@link Pap} (seal fence),
 *       {@link ByteArray} (plain + pinned + freeze), and {@link BigNatOps}
 *       round-trips.</li>
 *   <li>Wave 22A {@link BigNatOps} training turn ({@link
 *       #trainBigNatOps}): multi-thousand-iteration arithmetic/mod/show
 *       over multi-limb operands, past the C2 compile threshold.</li>
 *   <li>Link/load lanes: {@link ImportBootstrap} register/lookup round-trip
 *       (reset afterwards), an empty {@link Linker} construction, and —
 *       only with {@code --expect-boot} or when the resources are visible —
 *       {@link Loader} verify + define of core {@code boot-archive} classes
 *       ({@code GHC.Internal.Base}, {@code GHC.Internal.Arr}), which is the
 *       expensive class-verification/linking work cold programs pay.</li>
 *   <li>FFI lanes ({@link #trainFfiDowncall}): generic libc downcall shapes
 *       through the exact generated-code entries ({@code abs} via {@link
 *       MallocOps#invokeForeignPlan1L}, {@code strnlen} via {@link
 *       MallocOps#invokeForeignPlanP1L}, {@code strlen} via {@link
 *       MallocOps#invokeForeignPlan}) plus one upcall-stub generation and
 *       invocation round trip, past the C2 threshold so the {@code
 *       -XX:AOTCache} keeps the FFI plan/link/downcall lanes hot. No
 *       benchmark symbol is referenced; the plan cache is cleared
 *       afterwards.</li>
 *   <li>Cold-path lanes ({@link #trainColdPath}): a small synthetic wired
 *       program linked, emitted, parsed, and fast-relinked in memory plus
 *       a real {@link StartupEvents} attach/shutdown on a scratch
 *       scheduler. Cold forks otherwise pay first-touch class loading and
 *       interpretation for the link/verify/event path ({@code Linker}/
 *       {@code WiredImage}/{@code Loader}/{@code Json}, SHA-256 provider
 *       init, {@code TimerService}/{@code NioWait} and the NIO channel
 *       providers) on top of every program; training records those
 *       classes and profiles into the {@code -XX:AOTCache} so cold forks
 *       reuse them. No workload-name, symbol, or constant special-casing;
 *       all registries are reset afterwards.</li>
 * </ol>
 *
 * <p>Exit 0 with {@code aot-warmup-ok ...} on stdout when every mandatory
 * turn passes. With {@code --expect-boot} a missing {@code boot-archive}
 * (no core classes visible to the loader) is a loud load refusal (exit
 * {@code 5}); without it the boot turn is skipped silently so the entry
 * also runs from bare RTS class directories during development.
 */
public final class AotWarmupMain {
  private AotWarmupMain() {}

  /** Driver exit for a refused training run (mirrors {@link Abi#EXIT_LOAD}). */
  static final int EXIT_LOAD = 5;

  /** Core {@code boot-archive} classes trained when visible, by internal name. */
  static final String[] BOOT_TRAINING_CLASSES = {
    "hs/ghc-internal/GHC/Internal/Base",
    "hs/ghc-internal/GHC/Internal/Arr",
  };

  /** Program iterations for the block-recursive dispatcher turn. */
  static final long WARMUP_N = 20000L;

  /**
   * Wave 22A: BigNatOps training rounds. Every hot arithmetic/mod/show
   * method below runs at least this many invocations, well past HotSpot
   * C2's 10,000-invocation compile threshold, so the training run
   * pre-compiles them at Tier-4 C2 into the {@code -XX:AOTCache}.
   * Public so qualification checks can execute the turn directly.
   */
  public static final int BIGNAT_WARMUP_ROUNDS = 12000;

  /**
   * Wave 33E: packed {@link Info} descriptor-table decode training rounds.
   * Every hot path below runs at least this many invocations, well past
   * HotSpot C2's 10,000-invocation compile threshold, so the training run
   * pre-compiles {@link Info#initPackedInfos} (both modes) plus the {@link
   * Pap#descriptor} interning leg at Tier-4 C2 into the {@code -XX:AOTCache}.
   * Public so qualification checks can execute the turn directly.
   */
  public static final int PACKED_INFO_WARMUP_ROUNDS = 12000;

  /**
   * FFI downcall/upcall training rounds. Every hot FFI entry below runs at
   * least this many invocations, well past HotSpot C2's 10,000-invocation
   * compile threshold, so the training run pre-compiles the FFI plan,
   * link, and downcall/upcall lanes into the {@code -XX:AOTCache}.
   * Public so qualification checks can execute the turn directly.
   */
  public static final int FFI_WARMUP_ROUNDS = 12000;

  // The FFI training payload lives as a local in trainFfiDowncall
  // (w278-s4d): no charset encode runs at AotWarmupMain class load for
  // training turns that never reach the FFI lane.

  /**
   * Lazily-resolved upcall echo handle (W281-s4d): the reflective
   * {@code findStatic} runs once on the first FFI training turn instead
   * of per call, and never at {@code AotWarmupMain} class load. A lookup
   * failure poisons only this holder; the caller wraps it exactly like
   * the former per-call lookup failure.
   */
  private static final class FfiEchoHolder {
    static final MethodHandle HANDLE;

    static {
      try {
        HANDLE = MethodHandles.lookup().findStatic(
            AotWarmupMain.class, "upcallEcho", MethodType.methodType(int.class, int.class));
      } catch (ReflectiveOperationException e) {
        throw new ExceptionInInitializerError(e);
      }
    }

    private FfiEchoHolder() {}
  }

  /**
   * See Note [B3 RTS BCO Cstr Perf] in {@link CStringOps}: every warmup
   * refusal diagnostic lives in one of these cold builders, so the
   * 12000-round training loops carry zero {@code invokedynamic} string
   * concatenation. All messages are byte-identical to the pre-B3 inline
   * forms. All 100% general-purpose: no benchmark, module, symbol, or
   * constant special-casing, no new flags.
   */
  private static IllegalStateException coldWarmupRound(String what, int round) {
    return new IllegalStateException("warmup " + what + " at round " + round);
  }

  private static IllegalStateException coldWarmupAt(String what, int round) {
    return new IllegalStateException("warmup " + what + " at " + round);
  }

  private static IllegalStateException coldCountedPreRound(int round) {
    return new IllegalStateException("warmup counted loop refused at pre-round " + round);
  }

  private static IllegalArgumentException coldBadArgumentRounds(String entry, int rounds) {
    return new IllegalArgumentException(entry + " warmup needs positive rounds: " + rounds);
  }

  private static IllegalStateException coldBadStateRounds(String entry, int rounds) {
    return new IllegalStateException(entry + " warmup needs positive rounds: " + rounds);
  }

  private static IllegalStateException coldFfiMismatch(String what, int round, Object got) {
    return new IllegalStateException(
        "FFI warmup " + what + " mismatch at round " + round + ": " + got);
  }

  private static IllegalStateException coldFfiFailed(Throwable t) {
    return new IllegalStateException("FFI warmup failed: " + t, t);
  }

  /**
   * Wave 22A: representative {@link BigNatOps} arithmetic/mod/show
   * training turn over multi-limb operands (add, sub, mul, quotRem,
   * powMod, gcd, integerMod, D&amp;C show length + show-byte fold).
   * Operands rotate through a small pool so no call folds to a constant
   * while sizes stay bounded; every call must succeed or the training
   * run refuses loudly. Returns 1.
   * Wave 28F: plus {@code >= 32}-limb (2048-bit) {@link BigInteger}
   * crossover training (2-limb and 64-limb {@code mul}/{@code quotRem}/
   * {@code quotRemWord}/{@code pow2}/{@code foldShowBytes} +
   * {@code BigInteger} multiply/divide/toString) within the same
   * {@code < 150ms} wall budget, so the Leyden {@code -XX:AOTCache} keeps
   * the crossover hot for {@code bignum-arith-show}.
   */
  public static int trainBigNatOps(int rounds) {
    if (rounds <= 0) {
      throw coldBadArgumentRounds("BigNatOps", rounds);
    }
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    ByteArray[] pool = {
      BigNatOps.fromBigInteger(new BigInteger("123456789012345678901234567890123456789012345678901234567890")),
      BigNatOps.fromBigInteger(new BigInteger("987654321098765432109876543210987654321098761234567890123456789")),
      BigNatOps.fromBigInteger(new BigInteger("170141183460469231731687303715884105729")),
      BigNatOps.fromBigInteger(new BigInteger("340282366920938463463374607431768211457")),
      BigNatOps.fromBigInteger(new BigInteger("115792089237316195423570985008687907853")),
      BigNatOps.fromBigInteger(new BigInteger("104729")),
      BigNatOps.fromBigInteger(new BigInteger("1299709")),
      BigNatOps.fromBigInteger(new BigInteger("15485863")),
    };
    Info infoIS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
    Info infoIP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
    Info infoIN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
    BigNatOps.cacheIntegerInfos(infoIS, infoIP, infoIN);
    // W28F: 8-element ring mixing IS, 2-limb IP, 4-limb IP and 64/65-limb
    // IP (25% >= 32-limb), so every direct helper + show leg below trains
    // with balanced <32- and >=32-limb branch profiles (no Leyden JEP 515
    // uncommon_trap deopt on bignum-arith-show's 15-iteration run). All
    // entries are provably nonzero, so every div/mod below must succeed.
    Con twoIS = new Con.W1(infoIS, 2L);
    ByteArray mod64pre =
        BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)));
    ByteArray plus64pre =
        BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(123456789L)));
    Con bigIPpre = new Con.R1(infoIP, mod64pre);
    Con bigIP2pre = new Con.R1(infoIP, plus64pre);
    Con[] ints = {
      new Con.W1(infoIS, 123456789L),
      new Con.W1(infoIS, -987654321L),
      new Con.W1(infoIS, 42424242L),
      new Con.R1(infoIP, pool[0]),
      new Con.R1(infoIP, pool[1]),
      new Con.R1(infoIP, pool[3]),
      bigIP2pre,
      bigIPpre,
    };
    Con isZero = new Con.W1(infoIS, 0L);
    // Fixed sub direction (a >= b provably: pool[1] is the largest entry)
    // and odd prime powMod moduli, so every call below must succeed.
    if (BigNatOps.toBigInteger(pool[1]).compareTo(BigNatOps.toBigInteger(pool[0])) < 0) {
      throw new IllegalStateException("warmup pool order changed");
    }
    for (int k = 5; k < 8; k++) {
      if (BigNatOps.toBigInteger(pool[k]).signum() == 0) {
        throw new IllegalStateException("warmup mod pool holds zero");
      }
    }
    // W28F: 64-limb (>= 32-limb crossover) training shapes: the
    // bignum-arith-show modulus (2^4096 - 159, 64 limbs) and value
    // (2^4096 + seed, 65 limbs), plus their BigInteger views for direct
    // multiply/divide/toString training. One-time setup outside the loop
    // (shared with the 8-element ints[] ring above).
    ByteArray mod64 = mod64pre;
    ByteArray plus64 = plus64pre;
    BigInteger mod64BI = BigNatOps.toBigInteger(mod64);
    BigInteger plus64BI = BigNatOps.toBigInteger(plus64);
    BigInteger[] smallBIs = new BigInteger[pool.length];
    for (int k = 0; k < pool.length; k++) {
      smallBIs[k] = BigNatOps.toBigInteger(pool[k]);
    }
    Con bigIP = new Con.R1(infoIP, mod64);
    Con bigIP2 = new Con.R1(infoIP, plus64);
    // W28F: arithKernel-shape $jvmDirect operands, shared by the in-loop
    // every-2nd-round profile training below and the post-loop
    // differential: IS * IS 128-bit overflow pair, the two 2-limb ring
    // entries, and the 64-limb modulus.
    Con ovfA = new Con.W1(infoIS, 6364136223846793005L);
    Con ovfB = new Con.W1(infoIS, 9223372036854775783L);
    // Wave 34A: the carry-overflow probe divisor (2^64 as a 2-limb IP),
    // shared by the in-loop div/mod training below.
    Con twoPow64 = new Con.R1(infoIP,
        BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(64)));
    Con twoLimbIP = new Con.R1(infoIP, pool[2]);
    Con twoLimbIPB = new Con.R1(infoIP, pool[3]);
    ByteArray twoLimbA = pool[2];
    ByteArray twoLimbB = pool[3];
    BigInteger twoLimbABI = smallBIs[2];
    BigInteger twoLimbBBI = smallBIs[3];
    // W28F Fix-2: second provably-2-limb IP (2^100 + seed, 101 bits) for
    // the every-round IP(2)*IP(2) direct-helper training below. pool[3] is
    // 3 limbs (2^128 + 1), so it cannot serve as the second 2-limb factor.
    ByteArray twoLimbC =
        BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(987654321L)));
    Con twoLimbIPC = new Con.R1(infoIP, twoLimbC);
    // W34AT: zero-clone 1..5-limb divmod-lane training shapes: a 5-limb IP
    // (2^300 + seed) and a 1-limb IP divisor for the 5/1 quot128 chain.
    ByteArray fiveLimbs = BigNatOps.fromBigInteger(
        BigInteger.ONE.shiftLeft(300).add(BigInteger.valueOf(987654321L)));
    Con fiveLimbIP = new Con.R1(infoIP, fiveLimbs);
    Con oneLimbIP = new Con.R1(infoIP,
        BigNatOps.fromBigInteger(BigInteger.valueOf(1000000000000000003L)));
    if (BigNatOps.nLimbs(pool[0]) != 4 || BigNatOps.nLimbs(pool[1]) != 4
        || BigNatOps.nLimbs(pool[2]) != 2 || BigNatOps.nLimbs(twoLimbC) != 2
        || BigNatOps.nLimbs(fiveLimbs) != 5
        || BigNatOps.nLimbs(BigNatOps.fromBigInteger(
            BigInteger.valueOf(1000000000000000003L))) != 1) {
      throw new IllegalStateException("warmup tiny-shape pool changed");
    }
    long checksum = 0;
    // W28F-3F: train the counted Integer recurrence runner past HotSpot's
    // 15,000-invocation Tier-4 C2 threshold (16,000 calls x 16 rounds =
    // 256,000 backedges at BIGNAT_WARMUP_ROUNDS=12000; scaled down for fast
    // unit tests) so JEP 515 archives hot Tier-4 MDOs for runCountedIntegerLoop
    // and its helpers at the very top of BigNatOps.class.
    // Slice E: the counted body must keep the tag-3 driver shape (a
    // near-miss would silently train the generic runner and reintroduce
    // the uncommon-trap bias on the real kernel); refuse loudly instead.
    if (BigNatOps.countedSpecializedShape(CountedProgs.BODY) != 3) {
      throw new IllegalStateException("warmup counted body lost tag 3");
    }
    int countedRounds = Math.min(Math.max(rounds, rounds * 2), 16000);
    for (int i = 0; i < countedRounds; i++) {
      Con loopD = trainCountedLoop(f, ints, bigIP, twoLimbIP, i);
      if (loopD == null) {
        throw coldCountedPreRound(i);
      }
      checksum += loopD.info.tag;
    }
    for (int i = 0; i < rounds; i++) {
      ByteArray a = pool[i & 7];
      ByteArray b = pool[(i + 3) & 7];
      if (!BigNatOps.bigNatAdd(f, a, b) || !(f.r[0] instanceof ByteArray addR)) {
        throw coldWarmupRound("add failed", i);
      }
      checksum += BigNatOps.nLimbs(addR);
      if (!BigNatOps.bigNatSub(f, pool[1], pool[0]) || !(f.r[0] instanceof ByteArray subR)) {
        throw coldWarmupRound("sub failed", i);
      }
      checksum += BigNatOps.nLimbs(subR);
      if (!BigNatOps.bigNatMul(f, a, b) || !(f.r[0] instanceof ByteArray mulR)) {
        throw coldWarmupRound("mul failed", i);
      }
      checksum += BigNatOps.nLimbs(mulR);
      if (!BigNatOps.bigNatQuotRem(f, mulR, b)
          || !(f.r[0] instanceof ByteArray) || !(f.r[1] instanceof ByteArray)) {
        throw coldWarmupRound("quotRem failed", i);
      }
      checksum += BigNatOps.nLimbs((ByteArray) f.r[0]) + BigNatOps.nLimbs((ByteArray) f.r[1]);
      if ((i & 7) == 0) {
        ByteArray base = pool[(i + 1) & 7];
        ByteArray exp = pool[(i + 2) & 7];
        ByteArray mod = pool[5 + (i & 1)];
        if (!BigNatOps.bigNatPowMod(f, base, exp, mod) || !(f.r[0] instanceof ByteArray powR)) {
          throw coldWarmupRound("powMod failed", i);
        }
        checksum += BigNatOps.nLimbs(powR);
        if (!BigNatOps.bigNatGcd(f, a, b) || !(f.r[0] instanceof ByteArray gcdR)) {
          throw coldWarmupRound("gcd failed", i);
        }
        checksum += BigNatOps.nLimbs(gcdR);
      }
      Object ma = ints[i & 7];
      Object mb = ints[(i + 1) & 7];
      if (!BigNatOps.integerMod(f, ma, mb, infoIS, infoIP, infoIN)
          || !(f.r[0] instanceof Con modR)) {
        throw coldWarmupRound("integerMod failed", i);
      }
      checksum += BigNatOps.integerShowLength(modR);
      // W28F-2: $jvmDirect register-helper training over the same pair
      // (past the C2 threshold alongside the eager legs above): direct
      // add/sub/mul/mod/toInt must answer the exact eager value, and the
      // zero-divisor legs must refuse (null) like the eager divZero path.
      Con addD = BigNatOps.integerAddDirect(f, ma, mb);
      Con subD = BigNatOps.integerSubDirect(f, ma, mb);
      Con mulD = BigNatOps.integerMulDirect(f, ma, mb);
      Con modD = BigNatOps.integerModDirect(f, ma, mb);
      if (addD == null || subD == null || mulD == null || modD == null) {
        throw coldWarmupRound("integerDirect refused", i);
      }
      if (!BigNatOps.integerAdd(f, ma, mb, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], addD)) {
        throw coldWarmupRound("integerAddDirect mismatch", i);
      }
      if (!BigNatOps.integerSub(f, ma, mb, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], subD)) {
        throw coldWarmupRound("integerSubDirect mismatch", i);
      }
      if (!BigNatOps.integerMul(f, ma, mb, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], mulD)) {
        throw coldWarmupRound("integerMulDirect mismatch", i);
      }
      if (!conEquals(modR, modD)) {
        throw coldWarmupRound("integerModDirect mismatch", i);
      }
      if ((i & 1) == 0) {
        if (!BigNatOps.integerXor(f, ma, mb, infoIS, infoIP, infoIN)
            || !(f.r[0] instanceof Con xorR)) {
          throw coldWarmupRound("integerXor failed", i);
        }
        checksum += xorR.info.tag;
      }
      // W28F: arithKernel-shape $jvmDirect profile training every 2nd
      // round (6000 calls at 12000 rounds): IS * IS 128-bit overflow,
      // 2-limb * 2-limb, 4-limb + 4-limb, and 2-limb mod 64-limb. These
      // previously trained only 32 times after the loop, so HotSpot's MDO
      // branch counters baked uncommon_trap deopts on IS * IS overflow
      // and isSmallVsWide (IP vs IP) into the Leyden AOTCache.
      if ((i & 1) == 0) {
        Con mulOvfD = BigNatOps.integerMulDirect(f, ovfA, ovfB);
        if (mulOvfD == null || mulOvfD.info == null || mulOvfD.info.tag == 1) {
          throw coldWarmupRound("IS*IS overflow direct refused", i);
        }
        checksum += mulOvfD.info.tag + BigNatOps.integerShowLength(mulOvfD);
        Con mul2D = BigNatOps.integerMulDirect(f, twoLimbIP, twoLimbIPB);
        if (mul2D == null) {
          throw coldWarmupRound("2-limb mul direct refused", i);
        }
        checksum += mul2D.info.tag;
        Con add4D = BigNatOps.integerAddDirect(f, ints[3], ints[4]);
        if (add4D == null) {
          throw coldWarmupRound("4-limb add direct refused", i);
        }
        checksum += add4D.info.tag;
        Con modWD = BigNatOps.integerModDirect(f, twoLimbIP, bigIP);
        if (modWD == null) {
          throw coldWarmupRound("2-limb mod 64-limb direct refused", i);
        }
        checksum += BigNatOps.integerShowLength(modWD);
      }
      if (!BigNatOps.integerToInt(f, ma)) {
        throw coldWarmupRound("integerToInt refused", i);
      }
      long eagerToInt = f.w[0];
      long directToInt = BigNatOps.integerToIntDirect(f, ma);
      if (f.jvmDirectAbort || eagerToInt != directToInt) {
        throw coldWarmupRound("integerToIntDirect mismatch", i);
      }
      f.jvmDirectAbort = false;
      if (BigNatOps.integerModDirect(f, ma, BigNatOps.boxIS(f, 0L, infoIS)) != null
          || BigNatOps.integerQuotDirect(f, ma, BigNatOps.boxIS(f, 0L, infoIS)) != null
          || BigNatOps.integerRemDirect(f, ma, BigNatOps.boxIS(f, 0L, infoIS)) != null) {
        throw coldWarmupAt("integerDirect zero divisor answered", i);
      }
      // W28F Fix-2: tiny-shape direct-helper profile training every round
      // (IS(0), IS(0)+IP(4), IP(2)+IS(pos/neg), IP(2)*IP(2), IP(4)+IP(2)),
      // so the <=2-limb magLimb/addMagFast/mulMag2x2 lanes carry hot Tier-4
      // MDO profiles in the Leyden AOTCache.
      Con wZero = BigNatOps.integerAddDirect(f, isZero, isZero);
      Con wZ4 = BigNatOps.integerAddDirect(f, isZero, ints[3]);
      Con w2p = BigNatOps.integerAddDirect(f, twoLimbIP, ints[0]);
      Con w2n = BigNatOps.integerAddDirect(f, twoLimbIP, ints[1]);
      Con w22 = BigNatOps.integerMulDirect(f, twoLimbIP, twoLimbIPC);
      Con w42 = BigNatOps.integerAddDirect(f, ints[3], twoLimbIP);
      if (wZero == null || wZ4 == null || w2p == null || w2n == null
          || w22 == null || w42 == null) {
        throw coldWarmupRound("tiny-shape direct refused", i);
      }
      // W28F-3E: fused Word / MulAdd helper training over representative
      // IS, 2-limb IP and 4-limb IP shapes (non-null and parity-checked
      // every 64th round), so all 6 helpers plus the isSmallVsWide
      // canonical-words lane and mulMag2x2 compile to Tier 4 C2 during
      // -XX:AOTMode=record. W28F-3F: the per-round MulAdd pair runs every
      // 8th round (1500 calls at 12000 rounds) so the warmup stays fast.
      Con mwD = BigNatOps.integerMulWordDirect(f, 104729L, ints[(i + 3) & 7]);
      Con m2D = BigNatOps.integerMul2WordsDirect(f, 6364136223846793005L, 1442695040888963407L);
      Con awD = BigNatOps.integerAddWordDirect(f, -42L, ints[i & 7]);
      Con a2D = BigNatOps.integerAdd2WordsDirect(f, 104729L, -42L);
      if (mwD == null || m2D == null || awD == null || a2D == null) {
        throw coldWarmupRound("fused word direct refused", i);
      }
      checksum += mwD.info.tag + m2D.info.tag * 3 + awD.info.tag * 7 + a2D.info.tag * 11;
      if ((i & 7) == 0) {
        Con mwaD = BigNatOps.integerMulWordAddDirect(f, 104729L, ints[(i + 3) & 7], ints[(i + 5) & 7]);
        Con maD = BigNatOps.integerMulAddDirect(f, ints[i & 7], ints[(i + 1) & 7], ints[(i + 2) & 7]);
        if (mwaD == null || maD == null) {
          throw coldWarmupRound("fused muladd direct refused", i);
        }
        checksum += mwaD.info.tag * 13 + maD.info.tag * 17;
      }
      if ((i & 63) == 0) {
        Object one = new Con.W1(infoIS, 1L);
        // The (1 * x) / (0 + x) forms isolate the fused input lanes while
        // staying exactly on the eager legs.
        if (!BigNatOps.integerMul(f, one, ints[(i + 3) & 7], infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0],
                BigNatOps.integerMulWordDirect(f, 1L, ints[(i + 3) & 7]))) {
          throw coldWarmupRound("mulWord parity mismatch", i);
        }
        if (!BigNatOps.integerAdd(f, isZero, ints[(i + 1) & 7], infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0],
                BigNatOps.integerAddWordDirect(f, 0L, ints[(i + 1) & 7]))) {
          throw coldWarmupRound("addWord parity mismatch", i);
        }
        if (!BigNatOps.integerMul(f, one, ints[(i + 3) & 7], infoIS, infoIP, infoIN)) {
          throw coldWarmupRound("mulWordAdd eager mul refused", i);
        }
        Object prod = f.r[0];
        if (!BigNatOps.integerAdd(f, prod, isZero, infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0],
                BigNatOps.integerMulWordAddDirect(f, 1L, ints[(i + 3) & 7], isZero))) {
          throw coldWarmupRound("mulWordAdd parity mismatch", i);
        }
        if (!BigNatOps.integerMul(f, one, ints[(i + 3) & 7], infoIS, infoIP, infoIN)) {
          throw coldWarmupRound("mulAdd eager mul refused", i);
        }
        Object prod2 = f.r[0];
        if (!BigNatOps.integerAdd(f, prod2, ints[(i + 5) & 7], infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0],
                BigNatOps.integerMulAddDirect(f, one, ints[(i + 3) & 7], ints[(i + 5) & 7]))) {
          throw coldWarmupRound("mulAdd parity mismatch", i);
        }
        checksum += 1;
      }
      checksum += wZero.info.tag + wZ4.info.tag * 3 + w2p.info.tag * 7
          + w2n.info.tag * 11 + w22.info.tag * 13 + w42.info.tag * 17;
      checksum += addD.info.tag + subD.info.tag * 3 + mulD.info.tag * 7 + directToInt;
      // Wave 34A: div/fromWord/toWord/abs/negate/signum/cmp/quotRem/
      // divMod register-helper training (past C2 with balanced IS/IP/IN
      // shapes, so the Leyden AOTCache carries hot Tier-4 MDO profiles
      // for the carry-overflow and integer-divmod hot loops). Every pair
      // below is parity-checked against its eager leg.
      Con divD = BigNatOps.integerDivDirect(f, ma, mb);
      if (divD == null) {
        throw coldWarmupRound("integerDivDirect refused", i);
      }
      if (!BigNatOps.integerDiv(f, ma, mb, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], divD)) {
        throw coldWarmupRound("integerDivDirect mismatch", i);
      }
      checksum += divD.info.tag * 19;
      if ((i & 1) == 0) {
        Con div64D = BigNatOps.integerDivDirect(f, twoLimbIP, twoPow64);
        Con mod64D = BigNatOps.integerModDirect(f, twoLimbIP, twoPow64);
        if (div64D == null || mod64D == null) {
          throw coldWarmupRound("2-limb div/mod 2^64 refused", i);
        }
        if (!BigNatOps.integerDiv(f, twoLimbIP, twoPow64, infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0], div64D)) {
          throw coldWarmupRound("2-limb div 2^64 mismatch", i);
        }
        if (!BigNatOps.integerMod(f, twoLimbIP, twoPow64, infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0], mod64D)) {
          throw coldWarmupRound("2-limb mod 2^64 mismatch", i);
        }
        checksum += div64D.info.tag * 23 + BigNatOps.integerShowLength(mod64D);
        Con fwPos = BigNatOps.integerFromWordDirect(f, 42L);
        Con fwMax = BigNatOps.integerFromWordDirect(f, -1L);
        if (fwPos == null || fwMax == null) {
          throw coldWarmupRound("integerFromWordDirect refused", i);
        }
        if (!BigNatOps.integerFromWord(f, 42L, infoIS, infoIP)
            || !conEquals((Con) f.r[0], fwPos)) {
          throw coldWarmupRound("integerFromWordDirect mismatch", i);
        }
        if (!BigNatOps.integerFromWord(f, -1L, infoIS, infoIP)
            || !conEquals((Con) f.r[0], fwMax)) {
          throw coldWarmupAt("integerFromWordDirect maxBound mismatch", i);
        }
        if (fwMax.info == null || fwMax.info.tag != 2) {
          throw coldWarmupAt("integerFromWordDirect maxBound not IP", i);
        }
        checksum += fwPos.info.tag + fwMax.info.tag * 3;
        long twD = BigNatOps.integerToWordDirect(f, ma);
        if (f.jvmDirectAbort) {
          throw coldWarmupRound("integerToWordDirect aborted", i);
        }
        f.jvmDirectAbort = false;
        if (!BigNatOps.integerToWord(f, ma)) {
          throw coldWarmupRound("integerToWord refused", i);
        }
        if (f.w[0] != twD) {
          throw coldWarmupRound("integerToWordDirect mismatch", i);
        }
        checksum += twD;
        Con absD = BigNatOps.integerAbsDirect(f, ma);
        Con negD = BigNatOps.integerNegateDirect(f, ma);
        Con sgnD = BigNatOps.integerSignumDirect(f, ma);
        if (absD == null || negD == null || sgnD == null) {
          throw coldWarmupRound("abs/negate/signum direct refused", i);
        }
        if (!BigNatOps.integerAbs(f, ma, infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0], absD)) {
          throw coldWarmupRound("integerAbsDirect mismatch", i);
        }
        if (!BigNatOps.integerNegate(f, ma, infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0], negD)) {
          throw coldWarmupRound("integerNegateDirect mismatch", i);
        }
        if (!BigNatOps.integerSignum(f, ma, infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0], sgnD)) {
          throw coldWarmupRound("integerSignumDirect mismatch", i);
        }
        checksum += absD.info.tag + negD.info.tag * 3 + sgnD.info.tag * 7;
        long eqD = BigNatOps.integerCmpDirect(f, ma, mb, BigNatOps.CMP_EQ);
        long ltD = BigNatOps.integerCmpDirect(f, ma, mb, BigNatOps.CMP_LT);
        long gtD = BigNatOps.integerCmpDirect(f, ma, mb, BigNatOps.CMP_GT);
        if (f.jvmDirectAbort) {
          throw coldWarmupRound("integerCmpDirect aborted", i);
        }
        f.jvmDirectAbort = false;
        if (!BigNatOps.integerEq(f, ma, mb) || f.w[0] != eqD) {
          throw coldWarmupRound("integerCmpDirect EQ mismatch", i);
        }
        if (!BigNatOps.integerLt(f, ma, mb) || f.w[0] != ltD) {
          throw coldWarmupRound("integerCmpDirect LT mismatch", i);
        }
        if (!BigNatOps.integerGt(f, ma, mb) || f.w[0] != gtD) {
          throw coldWarmupRound("integerCmpDirect GT mismatch", i);
        }
        checksum += eqD + ltD * 3 + gtD * 7;
        UnboxedRet.RetRR qrD = BigNatOps.integerQuotRemDirect(f, ma, mb);
        UnboxedRet.RetRR dmD = BigNatOps.integerDivModDirect(f, ma, mb);
        if (qrD == null || dmD == null) {
          throw coldWarmupRound("quotRem/divMod direct refused", i);
        }
        if (!BigNatOps.integerQuotRem(f, ma, mb, infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0], (Con) qrD.r0)
            || !conEquals((Con) f.r[1], (Con) qrD.r1)) {
          throw coldWarmupRound("integerQuotRemDirect mismatch", i);
        }
        if (!BigNatOps.integerDivMod(f, ma, mb, infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0], (Con) dmD.r0)
            || !conEquals((Con) f.r[1], (Con) dmD.r1)) {
          throw coldWarmupRound("integerDivModDirect mismatch", i);
        }
        checksum += ((Con) qrD.r0).info.tag + ((Con) dmD.r1).info.tag * 3;
        // W34AT: zero-clone 1..5-limb $jvmDirect divmod-lane training (past
        // C2 with balanced equal/unequal small-wide shapes, so the Leyden
        // AOTCache carries hot Tier-4 MDO profiles for
        // quotRemTruncSmallDirect's single-compare/single-subtract and 5/1
        // quot128 lanes plus the probe-first divMod reuse derivation).
        // Every trip is quotRem-then-divMod on the same operands (the
        // checkPair shape) with eager parity, including an opposite-sign
        // pair for the flooring-adjust derivation.
        trainDivModPair(f, twoLimbIP, twoLimbIPC, infoIS, infoIP, infoIN, i);
        trainDivModPair(f, ints[3], twoLimbIP, infoIS, infoIP, infoIN, i);
        trainDivModPair(f, fiveLimbIP, oneLimbIP, infoIS, infoIP, infoIN, i);
        trainDivModPair(f, ints[1], twoLimbIP, infoIS, infoIP, infoIN, i);
        checksum += 5;
      }
      // W28F: $w$spowImpl1 register-helper training (past C2 with balanced
      // <32- and >=32-limb profiles): O(1) pow2 on alternating 4096/20-bit
      // exponents every round; eager parity + show length every 16th round.
      long powExp = (i & 1) == 0 ? 4096L : 20L;
      Con powD = BigNatOps.integerPowIntDirect(f, twoIS, powExp);
      if (powD == null) {
        throw coldWarmupRound("integerPowIntDirect refused", i);
      }
      // W34AZ: general integerPow/integerPowInteger training on the same
      // alternating exponents (pow2, general-shift, pure-limb, and BigInteger
      // legs ride the same C2 profile as bignum-arith-show's 2^bits).
      Con powG = BigNatOps.integerPow(f, twoIS, powExp);
      if (powG == null || !conEquals(powG, powD)) {
        throw coldWarmupRound("integerPow mismatch", i);
      }
      checksum += powG.info.tag;
      if ((i & 15) == 0) {
        if (!BigNatOps.integerPowInt(f, twoIS, powExp, infoIS, infoIP, infoIN)
            || !conEquals((Con) f.r[0], powD)) {
          throw coldWarmupRound("integerPowIntDirect mismatch", i);
        }
        checksum += BigNatOps.integerShowLength(powD);
        // W34AZ: general bases plus the lifted-exponent sentinel shape
        // against BigInteger (0/1/-1 edges, negative base parity).
        Con pow3 = BigNatOps.integerPow(f, new Con.W1(infoIS, 3L), 20L);
        Con powN2 = BigNatOps.integerPow(f, new Con.W1(infoIS, -2L), 21L);
        Con powZ = BigNatOps.integerPow(f, isZero, 20L);
        Con powO = BigNatOps.integerPow(f, new Con.W1(infoIS, -1L), 20L);
        Con want3 = BigNatOps.packInteger(f, BigInteger.valueOf(3L).pow(20), infoIS, infoIP, infoIN);
        Con wantN2 = BigNatOps.packInteger(f, BigInteger.valueOf(-2L).pow(21), infoIS, infoIP, infoIN);
        if (pow3 == null || powN2 == null || powZ == null || powO == null
            || !conEquals(pow3, want3)
            || !conEquals(powN2, wantN2)
            || !(powZ instanceof Con.W1 wz && wz.w0 == 0L)
            || !(powO instanceof Con.W1 wo && wo.w0 == 1L)) {
          throw coldWarmupRound("integerPow general-base mismatch", i);
        }
        Con powL = BigNatOps.integerPowInteger(f, twoIS, new Con.W1(infoIS, powExp));
        if (powL == null || !conEquals(powL, powD)) {
          throw coldWarmupRound("integerPowInteger mismatch", i);
        }
        checksum += pow3.info.tag + powN2.info.tag * 3 + powZ.info.tag * 5
            + powO.info.tag * 7 + powL.info.tag * 11;
      }
      if (BigNatOps.integerPowIntDirect(f, twoIS, -1L) != null
          || BigNatOps.integerPowInt(f, twoIS, -1L, infoIS, infoIP, infoIN)
          || BigNatOps.integerPow(f, twoIS, -1L) != null
          || BigNatOps.integerPowInteger(f, twoIS, new Con.W1(infoIS, -1L)) != null) {
        throw coldWarmupAt("integerPowInt negative exponent answered", i);
      }
      Con n = ints[(i + 2) & 7];
      long len = BigNatOps.integerShowLength(n);
      if (len <= 0) {
        throw coldWarmupRound("show length failed", i);
      }
      checksum += len;
      checksum += BigNatOps.foldShowBytes(n, 0L, (acc, v) -> acc * 131 + v);
      // W28F: 65-limb show training (decimalBytesBase + divQuot1e19 over
      // bigIP2, 3000 calls at 12000 rounds) alongside the ring show leg
      // above, so the >= 32-limb show profile matches the < 32-limb one.
      if ((i & 3) == 0) {
        checksum += BigNatOps.foldShowBytes(bigIP2, 0L, (acc, v) -> acc * 131 + v);
        checksum += BigNatOps.integerShowLength(bigIP2);
        // W28F: integerToStringBytes profile training (3000 calls at 12000
        // rounds on the 65-limb bigIP2 plus the small/medium ring value):
        // the showKernel path had zero Leyden profile across the 45-call
        // fork. The 65-limb value renders exactly 1234 digits.
        byte[] bigBytes = BigNatOps.integerToStringBytes(bigIP2);
        if (bigBytes == null || bigBytes.length != 1234) {
          throw coldWarmupRound("integerToStringBytes(bigIP2) failed", i);
        }
        checksum += bigBytes.length;
        byte[] nBytes = BigNatOps.integerToStringBytes(n);
        if (nBytes == null) {
          throw coldWarmupRound("integerToStringBytes(n) failed", i);
        }
        checksum += nBytes.length;
      }
      // W28F: lightweight direct BigInteger training on small shapes every
      // trip (pushes multiply/divide/toString past the C2 threshold with
      // sub-microsecond allocs), plus 64-limb crossover training every
      // 16th trip (~750 trips at 12000 rounds) and a 64-limb-modulus
      // powMod every 64th trip (~187 trips): mul/quotRem/quotRemWord/pow2/
      // foldShowBytes over 2-limb and 64-limb BigNatOps shapes.
      checksum += smallBIs[i & 7].multiply(smallBIs[(i + 3) & 7]).bitLength();
      if ((i & 15) == 0) {
        if (!BigNatOps.bigNatMul(f, mod64, plus64) || !(f.r[0] instanceof ByteArray bigMul)) {
          throw coldWarmupRound("64-limb mul failed", i);
        }
        checksum += BigNatOps.nLimbs(bigMul);
        if (!BigNatOps.bigNatMul(f, twoLimbA, twoLimbB)
            || !(f.r[0] instanceof ByteArray twoMul)) {
          throw coldWarmupRound("2-limb mul failed", i);
        }
        checksum += BigNatOps.nLimbs(twoMul);
        if (!BigNatOps.bigNatQuotRem(f, bigMul, mod64)
            || !(f.r[0] instanceof ByteArray) || !(f.r[1] instanceof ByteArray)) {
          throw coldWarmupRound("64-limb quotRem failed", i);
        }
        checksum += BigNatOps.nLimbs((ByteArray) f.r[0]) + BigNatOps.nLimbs((ByteArray) f.r[1]);
        if (!BigNatOps.bigNatQuotRemWord(f, mod64, 1000000000000000000L)
            || !(f.r[0] instanceof ByteArray)) {
          throw coldWarmupRound("64-limb quotRemWord failed", i);
        }
        checksum += BigNatOps.nLimbs((ByteArray) f.r[0]) + f.w[0];
        Con p2 = BigNatOps.pow2(f, 4096L, infoIS, infoIP);
        if (p2 == null) {
          throw coldWarmupRound("pow2 failed", i);
        }
        checksum += BigNatOps.integerShowLength(p2);
        checksum += BigNatOps.foldShowBytes(bigIP, 0L, (acc, v) -> acc * 131 + v);
        checksum += BigNatOps.foldShowBytes(bigIP2, 0L, (acc, v) -> acc * 131 + v);
        checksum += BigNatOps.integerShowLength(bigIP);
        BigInteger bp = mod64BI.multiply(plus64BI);
        checksum += bp.bitLength();
        BigInteger[] bqr = bp.divideAndRemainder(mod64BI);
        checksum += bqr[0].bitLength() + bqr[1].bitLength();
        checksum += twoLimbABI.multiply(twoLimbBBI).bitLength();
        checksum += mod64BI.toString().length();
      }
      if ((i & 63) == 0) {
        if (!BigNatOps.bigNatPowMod(f, twoLimbA, pool[5], mod64)
            || !(f.r[0] instanceof ByteArray bigPow)) {
          throw coldWarmupRound("64-limb powMod failed", i);
        }
        checksum += BigNatOps.nLimbs(bigPow);
      }
      // W29G: integerToStringBytes decimal training (375 calls at 12000
      // rounds) so integerToStringBytes, decimalBytesFromMag,
      // decimalBytesBase, divPass2Chunks, and write19 carry hot Tier-4
      // MDO profiles in Leyden -XX:AOTCache.
      if ((i & 31) == 0) {
        byte[] showBytes = BigNatOps.integerToStringBytes(bigIP2);
        if (showBytes == null || showBytes.length < 1200) {
          throw coldWarmupRound("integerToStringBytes failed", i);
        }
        checksum += showBytes[i & 15];
      }
    }
    // Fix-1: integerToStringBytesBoxed + indexWord8 + length training
    // (5500 iterations over the 65-limb bigIP2, which renders exactly 1234
    // digits) so the boxed show path carries a hot Tier-4 MDO profile in
    // the Leyden -XX:AOTCache. W34AS: 5500 clears HotSpot's
    // Tier4InvocationThreshold (5000), so integerToStringBytesBoxed,
    // decimalBytesFromMag, and writeQuarters compile to Tier-4 C2 during
    // -XX:AOTMode=record instead of running the first AOT-cache consumer in
    // the interpreter.
    // W34AP: foldByteArrayLinear training on the same 1234-digit box, both
    // legs (affine sum with accMul == 1 and Horner with accMul == 10) plus
    // the empty-box identity, so the fused show-fold helper is Tier-4 C2
    // hot from fork startup. The empty-box identity is loop-invariant, so it
    // is checked once outside the loop.
    if (BigNatOps.foldByteArrayLinear(new ByteArray(0), 41L, 1L, 1L, -48L) != 41L
        || BigNatOps.foldByteArrayLinear(new ByteArray(0), 41L, 10L, 1L, -48L) != 41L
        || BigNatOps.foldByteArrayLinear(null, 41L, 1L, 1L, -48L) != 41L) {
      throw new IllegalStateException("warmup foldByteArrayLinear empty failed");
    }
    for (int i = 0; i < 5500; i++) {
      ByteArray boxed = BigNatOps.integerToStringBytesBoxed(bigIP2);
      if (boxed == null || boxed.length() != 1234) {
        throw coldWarmupAt("integerToStringBytesBoxed failed", i);
      }
      checksum += boxed.length();
      int blen = boxed.length();
      for (int j = 0; j < blen; j += 64) {
        checksum += ByteArrayOps.indexWord8(boxed, (long) j);
      }
      long digitSum = BigNatOps.foldByteArrayLinear(boxed, 0L, 1L, 1L, -48L);
      long idSum = BigNatOps.foldByteArrayLinear(boxed, 7L, 1L, 0L, 0L);
      if (idSum != 7L) {
        throw coldWarmupAt("foldByteArrayLinear identity failed", i);
      }
      long horner = BigNatOps.foldByteArrayLinear(boxed, 0L, 10L, 1L, -48L);
      checksum += digitSum + horner;
      long lenFold = BigNatOps.foldByteArrayLinear(boxed, 0L, 1L, 0L, 1L);
      if (lenFold != 1234L) {
        throw coldWarmupAt("foldByteArrayLinear length failed", i);
      }
      checksum += lenFold;
    }
    // W34AU: pure-limb base-2^64 Knuth-D (33- and 64-limb denominators
    // ride quotRemKnuth64 past the raised 256-limb crossover), mid-size
    // divide-and-conquer show (a 40-limb value splits via POW_1E19_32 at
    // the re-pinned 36-limb DC threshold), and the sparse IS(1) shift leg
    // feeding 2^bits - k moduli. The 5500-iteration 65-limb show loop
    // above already trains decimalBytesDC at the new threshold; this block
    // trains the Knuth-D engine and the shift leg to Tier-4 C2 alongside.
    ByteArray den33 = BigNatOps.fromBigInteger(
        BigInteger.ONE.shiftLeft(2112).subtract(BigInteger.valueOf(159)));
    BigInteger den33BI = BigNatOps.toBigInteger(den33);
    ByteArray val40pre = BigNatOps.fromBigInteger(
        BigInteger.ONE.shiftLeft(2560).add(BigInteger.valueOf(987654321L)));
    Con val40 = new Con.R1(infoIP, val40pre);
    String val40Ref = BigNatOps.toBigInteger(val40pre).toString();
    Con oneW = new Con.W1(infoIS, 1L);
    BigInteger twoPow4096 = BigInteger.ONE.shiftLeft(4096);
    for (int i = 0; i < 128; i++) {
      if (!BigNatOps.bigNatQuotRem(f, plus64, den33)
          || !(f.r[0] instanceof ByteArray) || !(f.r[1] instanceof ByteArray)) {
        throw coldWarmupAt("Knuth64 65/33 quotRem refused", i);
      }
      BigInteger[] want33 = plus64BI.divideAndRemainder(den33BI);
      if (!BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(want33[0])
          || !BigNatOps.toBigInteger((ByteArray) f.r[1]).equals(want33[1])) {
        throw coldWarmupAt("Knuth64 65/33 mismatch", i);
      }
      if (!BigNatOps.bigNatQuotRem(f, plus64, mod64)
          || !(f.r[0] instanceof ByteArray) || !(f.r[1] instanceof ByteArray)) {
        throw coldWarmupAt("Knuth64 65/64 quotRem refused", i);
      }
      BigInteger[] want64 = plus64BI.divideAndRemainder(mod64BI);
      if (!BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(want64[0])
          || !BigNatOps.toBigInteger((ByteArray) f.r[1]).equals(want64[1])) {
        throw coldWarmupAt("Knuth64 65/64 mismatch", i);
      }
      byte[] dcBytes = BigNatOps.integerToStringBytes(val40);
      if (dcBytes == null
          || !val40Ref.equals(new String(dcBytes, java.nio.charset.StandardCharsets.US_ASCII))) {
        throw coldWarmupAt("DC show 40-limb mismatch", i);
      }
      if (!BigNatOps.integerShiftL(f, oneW, 4096L, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], new Con.R1(infoIP,
              BigNatOps.fromBigInteger(twoPow4096)))) {
        throw coldWarmupAt("shiftL-1 4096 mismatch", i);
      }
      checksum += dcBytes.length + BigNatOps.integerShowLength((Con) f.r[0]);
    }
    // W28F: $jvmDirect IS * IS 128-bit overflow (the bignum-arith-show
    // arith limb shape: no ArithmeticException, exact packSignedLimbs
    // parity with the eager leg), 2-limb mod/quot/rem over the 64-limb
    // modulus, and full quot/rem/toInt direct-helper parity. (Operand Cons
    // are shared with the in-loop every-2nd-round profile training above;
    // this block keeps the exact eager/differential parity.)
    for (int i = 0; i < 32; i++) {
      Con mulOvfD = BigNatOps.integerMulDirect(f, ovfA, ovfB);
      if (mulOvfD == null) {
        throw new IllegalStateException("warmup IS*IS overflow direct refused");
      }
      if (mulOvfD.info == null || mulOvfD.info.tag == 1) {
        throw new IllegalStateException("warmup IS*IS overflow fit in IS");
      }
      if (!BigNatOps.integerMul(f, ovfA, ovfB, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], mulOvfD)) {
        throw new IllegalStateException("warmup IS*IS overflow mismatch");
      }
      checksum += mulOvfD.info.tag + BigNatOps.integerShowLength(mulOvfD);
      Object qa = ints[i & 7];
      Object qb = ints[(i + 2) & 7];
      Con quotD = BigNatOps.integerQuotDirect(f, qa, qb);
      Con remD = BigNatOps.integerRemDirect(f, qa, qb);
      Con modD2 = BigNatOps.integerModDirect(f, qa, qb);
      if (quotD == null || remD == null || modD2 == null) {
        throw coldWarmupAt("quot/rem/mod direct refused", i);
      }
      if (!BigNatOps.integerQuot(f, qa, qb, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], quotD)) {
        throw coldWarmupAt("integerQuotDirect mismatch", i);
      }
      if (!BigNatOps.integerRem(f, qa, qb, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], remD)) {
        throw coldWarmupAt("integerRemDirect mismatch", i);
      }
      long toIntD = BigNatOps.integerToIntDirect(f, qa);
      if (f.jvmDirectAbort) {
        throw coldWarmupAt("integerToIntDirect aborted", i);
      }
      f.jvmDirectAbort = false;
      checksum += quotD.info.tag + remD.info.tag * 3 + toIntD;
      Con modW = BigNatOps.integerModDirect(f, twoLimbIP, bigIP);
      if (modW == null) {
        throw coldWarmupAt("2-limb mod 64-limb refused", i);
      }
      if (!BigNatOps.integerMod(f, twoLimbIP, bigIP, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], modW)) {
        throw coldWarmupAt("2-limb mod 64-limb mismatch", i);
      }
      Con quotW = BigNatOps.integerQuotDirect(f, twoLimbIP, bigIP);
      Con remW = BigNatOps.integerRemDirect(f, twoLimbIP, bigIP);
      if (quotW == null || remW == null) {
        throw coldWarmupAt("2-limb quot/rem 64-limb refused", i);
      }
      checksum += BigNatOps.integerShowLength(modW) + quotW.info.tag + remW.info.tag;
    }
    // Wave 34A: quotRem/divMod register-helper training over 2..4-limb
    // shapes (past C2 alongside the IS/IS in-loop legs above), plus the
    // listIndexDirect spine lane. No extra Fiber is created (the shared
    // warmup fiber is reused), so isSingleFiberUnbounded() stays true.
    for (int i = 0; i < 32; i++) {
      Object qa = ints[(i + 3) & 7];
      Object qb = ints[(i + 5) & 7];
      UnboxedRet.RetRR qrW = BigNatOps.integerQuotRemDirect(f, qa, qb);
      UnboxedRet.RetRR dmW = BigNatOps.integerDivModDirect(f, qa, qb);
      if (qrW == null || dmW == null) {
        throw coldWarmupAt("4-limb quotRem/divMod refused", i);
      }
      if (!BigNatOps.integerQuotRem(f, qa, qb, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], (Con) qrW.r0)
          || !conEquals((Con) f.r[1], (Con) qrW.r1)) {
        throw coldWarmupAt("4-limb quotRem mismatch", i);
      }
      if (!BigNatOps.integerDivMod(f, qa, qb, infoIS, infoIP, infoIN)
          || !conEquals((Con) f.r[0], (Con) dmW.r0)
          || !conEquals((Con) f.r[1], (Con) dmW.r1)) {
        throw coldWarmupAt("4-limb divMod mismatch", i);
      }
      checksum += ((Con) qrW.r0).info.tag * 29 + ((Con) dmW.r0).info.tag * 31;
    }
    // The (:) spine lane: link-canonical in a linked program, null during
    // standalone RTS warmup (then listIndexDirect safely answers null).
    // Either way the abort flags are reset afterwards.
    Info consInfo = ListOps.canonicalConsInfo();
    if (consInfo != null) {
      Con e0 = new Con.W1(infoIS, 11L);
      Con e1 = new Con.W1(infoIS, 22L);
      Con e2 = new Con.W1(infoIS, 33L);
      Object spine = new Con.R2(consInfo, e0,
          new Con.R2(consInfo, e1,
              new Con.R2(consInfo, e2, new Con.W1(infoIS, 0L))));
      Object g0 = ThreadObserveOps.listIndexDirect(f, spine, 0L);
      Object g2 = ThreadObserveOps.listIndexDirect(f, spine, 2L);
      if (g0 != e0 || g2 != e2) {
        throw new IllegalStateException("warmup listIndexDirect mismatch");
      }
      if (ThreadObserveOps.listIndexDirect(f, spine, 3L) != null) {
        throw new IllegalStateException("warmup listIndexDirect OOB answered");
      }
      checksum += 7;
    } else if (ThreadObserveOps.listIndexDirect(f, twoLimbIP, 0L) != null) {
      throw new IllegalStateException("warmup listIndexDirect answered without canonical cons");
    }
    f.jvmDirectAbort = false;
    f.jvmDirectCooldown = 0;
    // W28F: 65-limb decimalBytesFromMag (plus64 = 2^4096 + seed) against
    // BigInteger.toString.
    long[] mag65 = new long[65];
    BigInteger t65 = plus64BI;
    for (int k = 0; k < 65; k++) {
      mag65[k] = t65.longValue();
      t65 = t65.shiftRight(64);
    }
    if (t65.signum() != 0) {
      throw new IllegalStateException("warmup mag65 decomposition overflowed");
    }
    byte[] digits65 = BigNatOps.decimalBytesFromMag(mag65);
    if (digits65 == null
        || !new String(digits65, StandardCharsets.US_ASCII).equals(plus64BI.toString())) {
      throw new IllegalStateException("warmup 65-limb decimalBytesFromMag mismatch");
    }
    checksum += digits65.length;
    if (checksum == 0) {
      throw new IllegalStateException("BigNatOps warmup checksum is zero");
    }
    return 1;
  }

  /**
   * Wave 33E: representative packed descriptor-table decode training turn
   * over block-mode entries (FUNCTION with explicit arity, THUNK with and
   * without the full-width capture proof, RETURN_POINT, JOIN) and
   * PAP-descriptor-mode names, including a nonzero-base chunk fill. Every
   * call must decode to the exact expected descriptor or the training run
   * refuses loudly. Returns 1.
   */
  public static int trainPackedInfos(int rounds) {
    if (rounds <= 0) {
      throw coldBadStateRounds("Packed Info", rounds);
    }
    WarmCode code = new WarmCode();
    String packed =
        "0,1,2,0,2,2,0,0;"
            + "1,6,1,1,0,1,1,1;"
            + "2,6,0,1,0,0,1,0;"
            + "3,2,1,1,0,1,1,0;"
            + "4,3,0,2,0,0,2,0;"
            + "5,1,0,3,3,0,3,0;";
    String names = "Warm.run\0Warm.thunk\0Warm.sel\0Warm.ret\0Warm.join\0Warm.pap\0";
    String papNames = "Warm.pap/A\0Warm.pap/B\0Warm.pap/C\0";
    Info[] infos = new Info[6];
    Info[] shifted = new Info[9];
    Info[] paps = new Info[3];
    long checksum = 0;
    for (int i = 0; i < rounds; i++) {
      Info.initPackedInfos(code, infos, packed, names, 0);
      if (infos[0].kind != Abi.FUNCTION || infos[0].formalArity != 2 || !"Warm.run".equals(infos[0].name)) {
        throw coldWarmupRound("packed infos FUNCTION mismatch", i);
      }
      if (infos[1].kind != Abi.THUNK || !infos[1].captureWordsFullWidth) {
        throw coldWarmupRound("packed infos THUNK proof mismatch", i);
      }
      if (infos[2].kind != Abi.THUNK || infos[2].captureWordsFullWidth) {
        throw coldWarmupRound("packed infos THUNK plain mismatch", i);
      }
      if (infos[3].kind != Abi.RETURN_POINT || infos[4].kind != Abi.JOIN) {
        throw coldWarmupRound("packed infos frame mismatch", i);
      }
      if (infos[5].formalArity != 3 || !"Warm.pap".equals(infos[5].name)) {
        throw coldWarmupRound("packed infos arity mismatch", i);
      }
      Info.initPackedInfos(code, shifted, packed, names, 3);
      if (shifted[0] != null || shifted[1] != null || shifted[2] != null) {
        throw coldWarmupRound("packed infos base overwrite", i);
      }
      if (shifted[3].label != 0 || shifted[8].formalArity != 3) {
        throw coldWarmupRound("packed infos base mismatch", i);
      }
      Info.initPackedInfos(null, paps, "", papNames, 0);
      if (paps[0] == null || paps[1] == null || paps[2] == null) {
        throw coldWarmupRound("packed pap null", i);
      }
      if (!"Warm.pap/B".equals(paps[1].name) || paps[0].kind != Abi.PAP) {
        throw coldWarmupRound("packed pap mismatch", i);
      }
      checksum += infos[0].formalArity + infos[1].label + paps[2].name.length();
    }
    if (checksum == 0) {
      throw new IllegalStateException("Packed Info warmup checksum is zero");
    }
    return 1;
  }

  /**
   * W28F-3F: one counted {@code Integer} loop runner training call (16
   * rounds of accumulate-and-reduce): {@code acc = (acc + twolimb^2 +
   * (twolimb + fourth) + sel(r)) mod modulus} with a round-dependent
   * {@code SEL} word, exercising {@code OP_W_ADD}/{@code MUL}/{@code
   * CMP_GE}/{@code SEL}, {@code OP_INT_FROM_W}, {@code OP_INT_MUL} 1x1
   * and 2x2, {@code OP_INT_ADD} 2-limb and 4-limb, and {@code OP_INT_MOD}
   * small-vs-64-limb. The hoisted invariant products/sums live in {@code
   * preProg} (computed once per call); only the accumulator step, the
   * counter bump, and the select stay in {@code bodyProg}.
   */
  // Holder (w278-s4d): both counted programs encode (and initialize
  // BigNatOps) only on first training use, never at class load.
  private static final class CountedProgs {
    static final String PRE = BigNatOps.encodeCountedProg(
      BigNatOps.COUNTED_OP_W_CMP_GE, 32, 2, 3,
      BigNatOps.COUNTED_OP_W_NEG, 33, 2, 0,
      BigNatOps.COUNTED_OP_W_SEL, 34, 32, (2 << 6) | 33,
      BigNatOps.COUNTED_OP_W_ADD, 35, 34, 4,
      BigNatOps.COUNTED_OP_INT_FROM_W, 32, 35, 0,
      BigNatOps.COUNTED_OP_INT_MUL, 33, 32, 2,
      BigNatOps.COUNTED_OP_INT_ADD, 34, 33, 4);

  /**
   * Slice E: the real 16-quad {@code arithKernel} body (tag 3, as {@link
   * BigNatOps#matchModMacBody} recognizes it): per-round linear limbs
   * around the in-body counter step, two in-body reductions, the
   * accumulator MAC, and the MOV epilogue. Register numbers are renumbered
   * from the freshly compiled {@code bignum-arith-show} shape so every
   * input the body reads is initialized on every call: the divisor rides
   * int reg 1 (the alternating loop invariant below), both linear
   * constants ride int reg 34 (written by {@code CountedProgs.PRE}
   * on every call; the real kernel's two hoisted constants share this
   * slot here so no pre-prologue change is needed), and int regs 0/2/3
   * ride the accumulator and the small invariants. The previous 17-quad
   * body matched no driver tag, so AOT training never called the
   * specialized ModMac drivers (uncommon-trap bias on the real kernel);
   * this body exercises the tag-3 narrow and wide lanes on every pre-round.
   */
    static final String BODY = BigNatOps.encodeCountedProg(
      BigNatOps.COUNTED_OP_INT_FROM_W, 32, 0, 0,
      BigNatOps.COUNTED_OP_INT_MUL, 33, 32, 1,
      BigNatOps.COUNTED_OP_INT_ADD, 36, 34, 33,
      BigNatOps.COUNTED_OP_INT_ADD, 37, 36, 3,
      BigNatOps.COUNTED_OP_W_ADD, 36, 0, 4,
      BigNatOps.COUNTED_OP_INT_FROM_W, 38, 36, 0,
      BigNatOps.COUNTED_OP_INT_MUL, 39, 38, 1,
      BigNatOps.COUNTED_OP_INT_ADD, 42, 34, 39,
      BigNatOps.COUNTED_OP_INT_ADD, 43, 42, 3,
      BigNatOps.COUNTED_OP_INT_MOD, 44, 43, 1,
      BigNatOps.COUNTED_OP_INT_MOD, 45, 37, 1,
      BigNatOps.COUNTED_OP_INT_MUL, 46, 45, 44,
      BigNatOps.COUNTED_OP_INT_ADD, 47, 0, 46,
      BigNatOps.COUNTED_OP_INT_MOD, 48, 47, 1,
      BigNatOps.COUNTED_OP_INT_MOV, 0, 48, 0,
      BigNatOps.COUNTED_OP_W_MOV, 0, 36, 0);

    private CountedProgs() {}
  }

  private static Con trainCountedLoop(Fiber f, Con[] ints, Con bigIP, Con twoLimbIP, int i) {
    // Slice E: the divisor (int reg 1, read by all three in-body DIVs)
    // alternates between the 64-limb modulus (wide lane), the 2-limb IP
    // (wide lane), and a 1-limb IS (narrow lane: every named register is
    // then at most 1 limb), so AOT training profiles both ModMac lanes of
    // the tag-3 driver. All three are provably non-zero, so no round faults.
    Object div = (i % 3 == 0) ? bigIP : ((i % 3 == 1) ? twoLimbIP : ints[0]);
    Object[] invRefs = {
      div,
      ints[0],
      ints[1],
      ints[2],
      ints[(i + 1) & 7]
    };
    long seed = (i & 1) == 0 ? (long) i + 42L : -(long) i - 7L;
    long[] invWords = {0L, 16L, seed, 0L, 1L, 8L};
    return BigNatOps.runCountedIntegerLoop(
        f, BigNatOps.COUNTED_CMP_GE, ints[i & 7], invRefs, invWords,
        CountedProgs.PRE, CountedProgs.BODY);
  }

  /**
   * W28F-2: exact value equality of two evaluated {@code Integer}
   * {@link Con}s (same constructor tag and same payload: {@code w0} for
   * {@code IS}, unsigned magnitude for {@code IP}/{@code IN}).
   */
  private static boolean conEquals(Con x, Con y) {
    if (x == null || y == null || x.info == null || y.info == null
        || x.info.tag != y.info.tag) {
      return false;
    }
    if (x instanceof Con.W1 wx && y instanceof Con.W1 wy) {
      return wx.w0 == wy.w0;
    }
    if (x instanceof Con.R1 rx && y instanceof Con.R1 ry
        && rx.r0 instanceof ByteArray bx && ry.r0 instanceof ByteArray by) {
      return BigNatOps.toBigInteger(bx).equals(BigNatOps.toBigInteger(by));
    }
    return false;
  }

  /**
   * W34AT: one checkPair-shape {@code $jvmDirect} divmod training trip:
   * quotRem then divMod on the same operands (so the probe-first reuse
   * derivation trains), each parity-checked against its eager leg.
   */
  private static void trainDivModPair(Fiber f, Object a, Object b,
      Info infoIS, Info infoIP, Info infoIN, int round) {
    UnboxedRet.RetRR qrD = BigNatOps.integerQuotRemDirect(f, a, b);
    UnboxedRet.RetRR dmD = BigNatOps.integerDivModDirect(f, a, b);
    if (qrD == null || dmD == null) {
      throw coldWarmupRound("quotRem/divMod direct refused", round);
    }
    if (!BigNatOps.integerQuotRem(f, a, b, infoIS, infoIP, infoIN)
        || !conEquals((Con) f.r[0], (Con) qrD.r0)
        || !conEquals((Con) f.r[1], (Con) qrD.r1)) {
      throw coldWarmupRound("integerQuotRemDirect mismatch", round);
    }
    if (!BigNatOps.integerDivMod(f, a, b, infoIS, infoIP, infoIN)
        || !conEquals((Con) f.r[0], (Con) dmD.r0)
        || !conEquals((Con) f.r[1], (Con) dmD.r1)) {
      throw coldWarmupRound("integerDivModDirect mismatch", round);
    }
  }

  /**
   * Plain-Java upcall target for the stub-generation training leg below: a
   * tiny pure {@code int -> int} arithmetic function, so the archived stub
   * profile matches the generic callback shape class.
   */
  private static int upcallEcho(int x) {
    return x * 3 + 7;
  }

  /**
   * FFI downcall/upcall training turn over generic libc shapes through the
   * exact generated-code entries: a pure {@code int32->int32} downcall
   * ({@code abs}) via {@link MallocOps#invokeForeignPlan1L}, a two-lane
   * {@code (addr,word)->word} downcall ({@code strnlen}) via the zero-alloc
   * {@link MallocOps#invokeForeignPlanP1L} entry, a boxed {@code
   * addr->word} downcall ({@code strlen}) via {@link
   * MallocOps#invokeForeignPlan}, and one upcall-stub generation plus
   * invocation round trip. No benchmark symbol is referenced: only
   * ubiquitous libc shapes train, so every FFI program maps the same
   * archived profiles.
   *
   * <p>Side-effect free: read-only libc queries over a private segment and
   * a pure stub target. The plan cache is cleared afterwards (like the
   * import/bootstrap turn), so no training-time native address leaks into
   * any later in-process use. Every answer is asserted, so training
   * refuses loudly on any semantic drift. Returns 1.
   */
  @SuppressWarnings("restricted")
  public static int trainFfiDowncall(int rounds) {
    if (rounds <= 0) {
      throw coldBadArgumentRounds("FFI", rounds);
    }
    // FFI training payload: fixed bytes, known length, no interior NUL,
    // so strnlen answers the bound and strlen answers the length.
    // W281-s4d: literal bytes — no charset lookup or encode per call;
    // still a local, so class load of AotWarmupMain allocates nothing.
    byte[] ffiTrainingBytes = {
      'g', 'h', 'c', '-', 'j', 'v', 'm', '-', 'f', 'f', 'i', '-',
      't', 'r', 'a', 'i', 'n', 'i', 'n', 'g'
    };
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    if (absPlan == null) {
      throw new IllegalStateException("FFI warmup: abs plan did not resolve");
    }
    Object strnlenPlan = MallocOps.resolveDowncallPlan("strnlen", "addr,word64->word64");
    if (strnlenPlan == null) {
      throw new IllegalStateException("FFI warmup: strnlen plan did not resolve");
    }
    Object strlenPlan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
    if (strlenPlan == null) {
      throw new IllegalStateException("FFI warmup: strlen plan did not resolve");
    }
    NativeSegment seg = new NativeSegment(ffiTrainingBytes.length + 1);
    try {
      for (int i = 0; i < ffiTrainingBytes.length; i++) {
        seg.setByte(i, ffiTrainingBytes[i]);
      }
      seg.setByte(ffiTrainingBytes.length, (byte) 0);
      Addr cstr = Addr.nativeAddr(seg, 0);
      long checksum = 0;
      for (int i = 0; i < rounds; i++) {
        int v = (i % 1000) + 1;
        long absGot =
            MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -(long) v);
        if (absGot != (long) v) {
          throw coldFfiMismatch("abs", i, absGot);
        }
        checksum += absGot;
        // Varying word lane so the bound profile is not a constant.
        long bound = ffiTrainingBytes.length - (i & 3);
        long strnlenGot = MallocOps.invokeForeignPlanP1L(
            strnlenPlan, "strnlen", "addr,word64->word64", cstr, bound);
        if (strnlenGot != bound) {
          throw coldFfiMismatch("strnlen", i, strnlenGot);
        }
        checksum += strnlenGot;
        // Boxed leg: the entry every miss/refusal observes.
        if ((i & 7) == 0) {
          Object boxed = MallocOps.invokeForeignPlan(
              strlenPlan, "strlen", "addr->word64", new Object[] {cstr});
          if (!(boxed instanceof Number n) || n.longValue() != ffiTrainingBytes.length) {
            throw coldFfiMismatch("strlen", i, boxed);
          }
          checksum += n.longValue();
        }
      }
      // Upcall leg: generate one stub for the pure target above and call
      // through it past the C2 threshold. The fully qualified FFM linker
      // is deliberate: the simple name belongs to ghcjvm.rts.Linker.
      try (Arena arena = Arena.ofConfined()) {
        // W281-s4d: cached echo handle + one nativeLinker() resolution.
        MethodHandle echo = FfiEchoHolder.HANDLE;
        FunctionDescriptor desc =
            FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
        java.lang.foreign.Linker nativeLinker = java.lang.foreign.Linker.nativeLinker();
        MemorySegment stub = nativeLinker.upcallStub(echo, desc, arena);
        MethodHandle call = nativeLinker.downcallHandle(desc);
        for (int i = 0; i < rounds; i++) {
          int x = (i % 1000) + 1;
          int upGot = (int) call.invokeExact(stub, x);
          if (upGot != x * 3 + 7) {
            throw coldFfiMismatch("upcall", i, upGot);
          }
          checksum += upGot;
        }
      }
      if (checksum == 0) {
        throw new IllegalStateException("FFI warmup checksum unexpectedly zero");
      }
      return 1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw coldFfiFailed(t);
    } finally {
      seg.close();
      MallocOps.clearForeignExports();
    }
  }

  /**
   * True when the startup-trace property is set non-blank. See Note
   * [Cold-Start Trace-Gated Timings] in {@link JarMain}: the training
   * entry must not initialize {@code StartupTimings} (label map,
   * enum map, deque) on untraced record/create runs either.
   */
  static boolean startupTraceOn() {
    // w291-e12: one implementation of the blank-safe trace scan (the
    // owning copy in JarMain, See Note [Cold-Start Trace-Gated
    // Timings] there); this delegate reads the property fresh on every
    // call exactly like the former local copy.
    return JarMain.startupTraceOn();
  }

  public static void main(String[] argv) {
    boolean traceOn = startupTraceOn();
    if (traceOn) {
      StartupTimings.startImage();
    }
    int status = run(argv);
    System.out.flush();
    System.err.flush();
    if (traceOn) {
      StartupTimings.finish(status);
    }
    System.exit(status);
  }

  static int run(String[] argv) {
    boolean expectBoot = false;
    for (String arg : argv) {
      if ("--expect-boot".equals(arg)) {
        expectBoot = true;
      } else {
        System.err.println("ghc-jvm: aot-warmup refused: unexpected argument: " + arg);
        return EXIT_LOAD;
      }
    }
    try {
      int bootLoaded = trainRts();
      int bootLinked = trainBootArchive(expectBoot);
      long sum = WARMUP_N * (WARMUP_N + 1) / 2;
      System.out.println("aot-warmup-ok rts=1 boot=" + bootLinked + " sum=" + sum);
      if (bootLoaded < 0) {
        throw new IllegalStateException("unreachable");
      }
      return 0;
    } catch (IllegalStateException | Loader.Rejected | Linker.Refused | Json.Refused e) {
      System.err.println("ghc-jvm: aot-warmup refused: " + e.getMessage());
      return EXIT_LOAD;
    } catch (IOException e) {
      System.err.println("ghc-jvm: aot-warmup load failed: " + e.getMessage());
      return EXIT_LOAD;
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: aot-warmup failed: " + e);
      return EXIT_LOAD;
    }
  }

  /**
   * Mandatory RTS turn: switch points, capability, scheduler, closure lanes,
   * import/bootstrap/link seams, and one dispatcher turn. Returns 1.
   */
  static int trainRts() throws Linker.Refused, Json.Refused {
    // Switch-point predicates (class initialization + volatile reads).
    boolean single = RtsSwitchPoints.isSingleCapability();
    boolean noPin = RtsSwitchPoints.isNoPinOrShrink();
    boolean noCompact = RtsSwitchPoints.isNoCompactRegions();
    boolean noPrompts = RtsSwitchPoints.isNoPrompts();
    boolean noAsync = RtsSwitchPoints.isNoAsyncThrow();
    if (single && noPin && noCompact && noPrompts && noAsync) {
      RtsSwitchPoints.mhSingleCapability();
    }
    // Capability + single-capability scheduler (no second capability, so
    // the single-capability speculation stays valid).
    new Capability(0);
    Scheduler scheduler = new Scheduler(1);
    if (scheduler.caps.size() != 1) {
      throw new IllegalStateException("scheduler published no capabilities");
    }
    // Constructor descriptors + closure lanes.
    Info intCon = Info.constructor("WarmInt", 1, new byte[0]);
    Info charCon = Info.constructor("WarmChar", 2, new byte[0]);
    Con c0 = Con.of0(1);
    Con cw = Con.ofWord1(2, 42L);
    Con cr = Con.ofRef1(3, c0);
    Con bi = Con.boxInt(intCon, 42L);
    Con bc = Con.boxChar(charCon, 65L);
    if (c0 == null || cw == null || cr == null || bi == null || bc == null) {
      throw new IllegalStateException("Con lane produced null");
    }
    // Thunk + Pap lanes.
    WarmCode code = new WarmCode();
    Info entry = Info.blockWithFormal(code, 0, Abi.FUNCTION, "Warm.run", 2, 0, 2, 2, 0);
    code.entry = entry;
    Info thunkInfo = Info.thunk(code, 0, "Warm.thunk");
    Thunk thunk = Thunk.ofWord1(thunkInfo, 9L);
    if (thunk == null) {
      throw new IllegalStateException("Thunk lane produced null");
    }
    Pap.seal();
    // ByteArray lanes (plain + pinned) and BigNat round-trip.
    ByteArray plain = new ByteArray(64);
    ByteArray pinned = new ByteArray(64, true);
    ByteArray frozen = plain.freeze();
    if (frozen == null || pinned == null) {
      throw new IllegalStateException("ByteArray lane produced null");
    }
    ByteArray nat = BigNatOps.fromBigInteger(BigInteger.valueOf(1234567890123456789L));
    BigInteger back = BigNatOps.toBigInteger(nat);
    if (!BigInteger.valueOf(1234567890123456789L).equals(back)) {
      throw new IllegalStateException("BigNatOps round-trip mismatch: " + back);
    }
    // Wave 22A: representative multi-thousand-iteration BigNatOps
    // arithmetic/mod/show training (sub-millisecond bignum-arith-show
    // otherwise runs below HotSpot C2's 10,000-invocation threshold in
    // Tier-0/C1, so -XX:AOTCache would keep BigNatOps lukewarm).
    if (trainBigNatOps(BIGNAT_WARMUP_ROUNDS) != 1) {
      throw new IllegalStateException("BigNatOps warmup turn mismatch");
    }
    // Wave 33E: packed Info descriptor-table decode training (past C2
    // alongside the BigNat turn above), so the -XX:AOTCache keeps
    // Info.initPackedInfos hot for class-load init on cold programs.
    if (trainPackedInfos(PACKED_INFO_WARMUP_ROUNDS) != 1) {
      throw new IllegalStateException("Packed Info warmup turn mismatch");
    }
    // Import/bootstrap seam round-trip (reset afterwards: the training JVM
    // must not leak registrations into any later in-process use).
    ImportBootstrap.register("warmup", "Warm", "sym", entry);
    try {
      Info found = ImportBootstrap.lookup("warmup", "Warm", "sym");
      if (found != entry) {
        throw new IllegalStateException("ImportBootstrap round-trip mismatch");
      }
      if (!ApplyBootstrap.ALLOWED_BOOTSTRAPS.isEmpty()
          && ImportBootstrap.BOOTSTRAP_DESC.isEmpty()) {
        throw new IllegalStateException("bootstrap descriptors missing");
      }
    } finally {
      ImportBootstrap.resetForTests();
    }
    // Perf P0 cold-boot: exercise the lazy CafBootstrap slow-path handle
    // (See CafBootstrap Note [Lazy Bootstrap Handles]) so Leyden record
    // runs compile the fill alongside the rest of the RTS turn. The cell
    // is a manifest Con, so the site seals at link with no fence; the
    // sealed target must answer the identical object, and the cleanup
    // below leaves zero residue for the dispatcher turn that follows.
    Con warmCaf = Con.boxInt(intCon, 7L);
    CafRegistry.register("Warm.Caf", warmCaf);
    try {
      CallSite warmSite =
          CafBootstrap.bootstrap(
              MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "warmup", "Warm", "Caf");
      if (warmSite.getTarget() == null) {
        throw new IllegalStateException("CAF warmup site has no target");
      }
      Object answered;
      try {
        answered = warmSite.getTarget().invokeExact();
      } catch (RuntimeException | Error e) {
        throw e;
      } catch (Throwable t) {
        throw new IllegalStateException("CAF warmup invoke failed: " + t, t);
      }
      if (answered != warmCaf) {
        throw new IllegalStateException("CAF warmup seal mismatch");
      }
    } finally {
      CafBootstrap.resetAll();
      CafRegistry.RUNTIME.resetForTest();
    }
    // Empty link union construction (Linker class init + validation path).
    Linker linker = new Linker(Map.of());
    if (linker == null) {
      throw new IllegalStateException("Linker construction produced null");
    }
    // FFI plan/link/downcall/upcall training (generic libc shapes through
    // the exact generated-code entries; plan cache cleared afterwards).
    // Runs before the dispatcher turn and spawns no fiber, so the
    // single-fiber speculation checked below is unaffected.
    if (trainFfiDowncall(FFI_WARMUP_ROUNDS) != 1) {
      throw new IllegalStateException("FFI warmup turn mismatch");
    }
    // Cold-path training: the link/verify/event lanes every fork pays.
    // Runs before the dispatcher turn and spawns no fiber for the same
    // single-fiber speculation reason (the events leg uses its own
    // scratch scheduler, which is shut down before returning).
    if (trainColdPath() != 1) {
      throw new IllegalStateException("cold-path warmup turn mismatch");
    }
    boolean singleFiberBefore = RtsSwitchPoints.isSingleFiberUnbounded();
    // One block-recursive dispatcher turn (Dispatcher/Fiber/Stop/Abi/Code).
    // Reuse the SAME Fiber across both turns so firstDispatchedFiber stays
    // unique and spSingleFiberUnbounded is NEVER invalidated during
    // -XX:AOTMode=record (otherwise HotSpot marks C2 methods speculating on
    // isSingleFiberUnbounded() not-entrant right before saving the AOTCache).
    Fiber warmFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    long acc = runWarmEntry(warmFiber, entry, WARMUP_N);
    long want = WARMUP_N * (WARMUP_N + 1) / 2;
    if (acc != want) {
      throw new IllegalStateException("warm dispatcher turn mismatch: " + acc + " want " + want);
    }
    // A second tiny turn on the same fiber so a resumed-fiber path also trains.
    long acc2 = runWarmEntry(warmFiber, entry, 100L);
    if (acc2 != 100L * 101L / 2L) {
      throw new IllegalStateException("warm dispatcher retry mismatch: " + acc2);
    }
    if (singleFiberBefore && !RtsSwitchPoints.isSingleFiberUnbounded()) {
      throw new IllegalStateException("aot-warmup invalidated singleFiberUnbounded");
    }
    return 1;
  }

  /*
   * Note [Cold-Start Training Program]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The cold-path training turn links a small synthetic wired program
   * (validating link, emit, parse, fast link) so the Leyden record run
   * observes the exact classes and profiles every cold fork pays for its
   * link/verify work: the `Linker` (both link shapes plus the integer
   * side tables), `WiredImage` (render, parse, digest verification),
   * `Loader` (check plus define), `Json` (manifest parse), the SHA-256
   * provider init, and the `Info`/CAF/import/bootstrap seams. The program
   * is deliberately tiny (four chained single-function modules) and runs
   * only a few iterations: the goal is recording the path's classes and
   * branch profiles into the AOT configuration, not C2-compiling the
   * linker (a handful of iterations cannot cross the C2 threshold, and
   * must not: the turn stays in the millisecond range). The module and
   * binding names are generic (no workload-name, symbol, or constant
   * special-casing); the entry keeps the production `:Main.main` root
   * shape so the fast-path match (`fastRootMatches`) trains exactly as
   * production links it. The turn is deterministic and side-effect free:
   * everything happens in memory, no file or socket is opened, and every
   * global registry the link touches is reset before returning, so the
   * dispatcher turn below observes a pristine runtime.
   */

  /** Cold-path training iterations per link shape (See Note [Cold-Start Training Program]). */
  static final int COLD_PATH_TRAINING_ROUNDS = 3;

  /**
   * Cold-path training turn (See Note [Cold-Start Training Program]):
   * synthetic wired program through the validating link, emit, parse,
   * and fast-link shapes, plus a real {@link StartupEvents} attach and
   * shutdown on a scratch scheduler. Returns 1; any deviation is a loud
   * training refusal, never a silent half-trained cache.
   */
  static int trainColdPath() {
    Map<String, byte[]> files = coldTrainingFiles();
    Map<String, Object> rootId = coldTrainingRootId();
    for (int i = 0; i < COLD_PATH_TRAINING_ROUNDS; i++) {
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
      CafBootstrap.resetAll();
      try {
        Linker linker = new Linker(files);
        Info[] roots = linker.linkRoot(rootId, "ColdMain", 1, java.util.List.of(),
            java.util.List.of("lifted"));
        if (roots[0] == null) {
          throw new IllegalStateException("cold-path training produced no entry");
        }
        byte[] image = linker.emitWiredImage();
        WiredImage.Image parsed = WiredImage.parse(image);
        if (parsed.modules().isEmpty() || !parsed.hasFastPlan()) {
          throw new IllegalStateException("cold-path training emitted no fast plan");
        }
        Map<String, byte[]> fastFiles = new HashMap<>(files);
        fastFiles.put(WiredImage.ENTRY, image);
        Linker fast = new Linker(fastFiles);
        Info[] fastRoots = fast.linkRoot(rootId, "ColdMain", 1, java.util.List.of(),
            java.util.List.of("lifted"));
        if (fastRoots[0] == null || !fast.fastPathEngagedForTest()) {
          throw new IllegalStateException("cold-path training missed the fast path");
        }
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        throw new IllegalStateException("cold-path training refused: " + e.getMessage(), e);
      } finally {
        CafRegistry.RUNTIME.resetForTest();
        ImportBootstrap.resetForTests();
        LinkerCondyBootstrap.resetForTest();
        CafBootstrap.resetAll();
      }
    }
    trainColdPathEvents();
    return 1;
  }

  /**
   * Cold-path events leg: real {@link StartupEvents} timers+NIO attach on
   * a scratch single-capability scheduler, then shutdown. Records the
   * `TimerService`, `NioWait`, and NIO channel-provider classes plus
   * their construction profiles; the channels close in shutdown, and the
   * scheduler is local, so nothing leaks into the training runtime.
   */
  private static void trainColdPathEvents() {
    Scheduler scheduler = new Scheduler(1);
    try {
      TimerService timers = StartupEvents.attachTimers(scheduler);
      if (timers == null) {
        throw new IllegalStateException("cold-path training attached no timers");
      }
      NioWait nio;
      try {
        nio = StartupEvents.attachNio(scheduler);
      } catch (IOException e) {
        throw new IllegalStateException(
            "cold-path training event attach failed: " + e.getMessage(), e);
      }
      if (nio == null) {
        throw new IllegalStateException("cold-path training attached no NIO device");
      }
    } finally {
      scheduler.shutdown();
    }
  }

  /** Production-shaped entry identity for the training program. */
  private static Map<String, Object> coldTrainingRootId() {
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding");
    id.put("module", ":Main");
    id.put("name", "main");
    id.put("ns", "v");
    id.put("unit", "main");
    return id;
  }

  /** One synthetic training binding id. */
  private static Map<String, Object> coldTrainingId(String module, String name) {
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", "main");
    return id;
  }

  /** One synthetic training function binding with the given references. */
  private static Map<String, Object> coldTrainingFn(
      String module, String name, java.util.List<Map<String, Object>> refs) {
    Map<String, Object> binding = new HashMap<>();
    binding.put("id", coldTrainingId(module, name));
    binding.put("refs", refs);
    binding.put("kind", "function");
    binding.put("label", 0);
    binding.put("arity", 1);
    binding.put("arg_reps", java.util.List.of());
    binding.put("result_reps", java.util.List.of("lifted"));
    return binding;
  }

  /** One synthetic training import edge. */
  private static Map<String, Object> coldTrainingImport(String module, String name) {
    Map<String, Object> dep = new HashMap<>();
    dep.put("id", coldTrainingId(module, name));
    dep.put("arity", 1);
    dep.put("arg_reps", java.util.List.of());
    dep.put("result_reps", java.util.List.of("lifted"));
    return dep;
  }

  /** Synthetic training manifest for one module. */
  private static byte[] coldTrainingManifest(String module, String internal,
      java.util.List<Map<String, Object>> bindings,
      java.util.List<Map<String, Object>> imports) {
    Map<String, Object> manifest = new HashMap<>();
    manifest.put("format", "ghc-jvm-link");
    manifest.put("version", 2);
    manifest.put("rts_abi", Abi.RTS_ABI);
    manifest.put("unit", "main");
    manifest.put("module", module);
    manifest.put("class", internal);
    manifest.put("bindings", bindings);
    manifest.put("imports", imports);
    manifest.put("statics", java.util.List.of());
    manifest.put("constructors", java.util.List.of());
    manifest.put("static_defs", java.util.List.of());
    return Json.render(manifest).getBytes(StandardCharsets.UTF_8);
  }

  /**
   * Synthetic training program bytes: {@code ColdMain -> Cold0 -> Cold1
   * -> Cold2} (single-function modules, production `:Main.main` root
   * shape). The class files are minimal DONE-returning `Code` units with
   * exact descriptors, so the real `Loader` check and define run.
   */
  private static Map<String, byte[]> coldTrainingFiles() {
    String[] modules = {"ColdMain", "Cold0", "Cold1", "Cold2"};
    Map<String, byte[]> files = new HashMap<>();
    for (int m = 0; m < modules.length; m++) {
      String module = modules[m];
      String internal = "hs/main/" + module;
      String selfName = module.equals("ColdMain") ? "main" : "f" + m;
      String selfModule = module.equals("ColdMain") ? ":Main" : module;
      java.util.List<Map<String, Object>> refs = new java.util.ArrayList<>();
      java.util.List<Map<String, Object>> imports = new java.util.ArrayList<>();
      if (m + 1 < modules.length) {
        String next = modules[m + 1];
        refs.add(coldTrainingId(next, "f" + (m + 1)));
        imports.add(coldTrainingImport(next, "f" + (m + 1)));
      }
      files.put(internal + ".class", coldTrainingClass(internal));
      files.put(internal + ".link.json", coldTrainingManifest(module, internal,
          java.util.List.of(coldTrainingFn(selfModule, selfName, refs)), imports));
    }
    return files;
  }

  /** Minimal DONE-returning `Code` unit with an exact descriptor. */
  private static byte[] coldTrainingClass(String internal) {
    ClassDesc self = ClassDesc.ofInternalName(internal);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(internal.replace('/', '.'));
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"),
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_int, ConstantDescs.CD_int));
            cb.areturn();
          });
    });
  }

  /** Block-recursive countdown: adds {@code n..1} into {@code w[1]}. */
  private static long runWarmEntry(Fiber f, Info entry, long n) {
    f.fuel = Abi.DEFAULT_FUEL;
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.w[1] = 0;
    f.next = entry;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("warm entry did not finish DONE, status=" + status);
    }
    return f.w[0];
  }

  /**
   * Optional {@code boot-archive} turn: verifies and defines core
   * {@code boot-archive} classes through the real {@link Loader} path.
   * Returns the number of classes defined, or 0 when no core class is
   * visible and {@code expectBoot} is false. With {@code expectBoot} a
   * missing archive is a loud {@link Loader.Rejected}.
   */
  static int trainBootArchive(boolean expectBoot) throws Loader.Rejected, IOException {
    ClassLoader cl = AotWarmupMain.class.getClassLoader();
    // W282-s5a: the map is allocated only after the first boot class is
    // actually visible, so the bare-RTS trivial lane (no boot-archive on
    // the classpath, expectBoot off) probes resources and returns 0
    // without allocating the staging map.
    Map<String, byte[]> files = null;
    for (String internal : BOOT_TRAINING_CLASSES) {
      String resource = internal + ".class";
      try (InputStream in = cl.getResourceAsStream(resource)) {
        if (in == null) {
          if (expectBoot) {
            throw new Loader.Rejected("aot-warmup: boot class not visible: " + resource);
          }
          return 0;
        }
        if (files == null) {
          files = new HashMap<>();
        }
        files.put(internal, in.readAllBytes());
      }
    }
    Loader loader = new Loader(files);
    for (String internal : files.keySet()) {
      loader.verify(internal, internal);
    }
    for (String internal : files.keySet()) {
      loader.load(internal, internal);
    }
    return files.size();
  }

  /** Minimal block-recursive {@link Code} for the warm dispatcher turn. */
  static final class WarmCode extends Code {
    Info entry;

    WarmCode() {}

    @Override
    public int run(int label, Fiber f) {
      if (f.w[0] == 0) {
        f.w[0] = f.w[1];
        return Abi.RETURN;
      }
      f.w[1] += f.w[0];
      f.w[0]--;
      f.next = entry;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }
}
