// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;

/**
 * Wave 31: dual-mode SIMD bulk kernels over {@code long[]} word lanes.
 *
 * <p>Two execution modes, selected once at class-init with no incubator
 * compile-time dependency (this file compiles under {@code --release 25
 * -Xlint:all -Werror} with zero incubator imports):
 *
 * <ul>
 *   <li>When {@code jdk.incubator.vector} is present in the boot {@link
 *   ModuleLayer} (an explicit {@code --add-modules=jdk.incubator.vector}
 *   JVM), per-kernel {@link MethodHandle}s bound reflectively against
 *   {@code LongVector}/{@code VectorSpecies}/{@code VectorOperators} run
 *   the SWAR/vector formulation (single NEON/AVX2 instructions after C2
 *   intrinsification). Binding is adaptive (methods are located by
 *   name+arity with automatic {@link MethodType} derivation from the
 *   erased signatures), so JDK skin changes degrade to the scalar path
 *   instead of failing.</li>
 *   <li>Otherwise (the default clean-{@code stderr} runtime, which never
 *   prints {@code WARNING: Using incubator modules} and stays Leyden-CDS
 *   clean), C2-{@code SuperWord}-shaped scalar loops run: {@code int}-counted
 *   {@code long[]} traversals with 4-way accumulator unrolling on reductions
 *   (breaking the loop-carried dependency so C2 emits 128-bit NEON {@code
 *   ldr}/{@code add.2d}/{@code cnt} or 256-bit AVX2), SWAR byte scans, and
 *   {@link java.util.Arrays} bulk primitives.</li>
 * </ul>
 *
 * <p>Both modes are bit-for-bit identical (verified by {@code
 * Wave31SimdAndDevirtCheck} across lengths {@code 0..16389} and odd
 * offsets, with and without the incubator module).
 *
 * <p>Package-private by design (ADR 0012 sandboxing): generated guest code
 * never names this class (it is absent from {@code Loader.RTS_ALLOWLIST});
 * entry points are exposed through the allowlisted {@link ByteArray} and
 * {@link Addr} bulk helpers, which own bounds-precedence and pin/SP_NO_PIN_OR_SHRINK
 * invariants.
 */
final class SimdVectorOps {
  private SimdVectorOps() {}

  /** Bulk threshold: slices of at least this many bytes route here. */
  static final int VECTOR_THRESHOLD_BYTES = 64;

  /**
   * Successful vector-kernel completions since class init (test
   * observability: proves the explicit {@code jdk.incubator.vector} path
   * executed rather than the scalar fallback).
   */
  private static long vectorCalls;

  /** Test-observable count of completed vector-path kernels. */
  static synchronized long vectorCalls() {
    return vectorCalls;
  }

  private static synchronized void noteVectorCall() {
    vectorCalls++;
  }

  /** SWAR mask: 0x00FF00FF00FF00FFL. */
  private static final long MASK_LO = 0x00FF00FF00FF00FFL;
  /** SWAR mask: 0x0000FFFF0000FFFFL. */
  private static final long MASK_MID = 0x0000FFFF0000FFFFL;
  /** SWAR one-bits per byte lane: 0x0101010101010101L. */
  private static final long ONES = 0x0101010101010101L;
  /** SWAR high-bit per byte lane: 0x8080808080808080L. */
  private static final long HIGH = 0x8080808080808080L;

  // ---------------------------------------------------------- vector binding

  /** True when the incubator module is resolved in the boot layer. */
  private static final boolean MODULE_PRESENT =
      ModuleLayer.boot().findModule("jdk.incubator.vector").isPresent();

  /** Preferred long species object ({@code VectorSpecies<LongVector>}), or null. */
  private static final Object SPECIES;
  /** Species vector length in lanes, or 0. */
  private static final int SPECIES_LEN;
  /** Bound handles (null when the vector path is unavailable). */
  private static final MethodHandle MH_FROM_ARRAY;
  private static final MethodHandle MH_INTO_ARRAY;
  private static final MethodHandle MH_ADD;
  private static final MethodHandle MH_SUB;
  private static final MethodHandle MH_MUL;
  private static final MethodHandle MH_AND;
  private static final MethodHandle MH_OR;
  private static final MethodHandle MH_XOR;
  private static final MethodHandle MH_LSHL;
  private static final MethodHandle MH_LSHR;
  private static final MethodHandle MH_REDUCE_ADD;
  private static final MethodHandle MH_COMPARE_NE;
  private static final MethodHandle MH_FIRST_TRUE;
  private static final MethodHandle MH_ZERO;
  private static final MethodHandle MH_BROADCAST;

  static {
    Object species = null;
    int speciesLen = 0;
    MethodHandle fromArray = null;
    MethodHandle intoArray = null;
    MethodHandle add = null;
    MethodHandle sub = null;
    MethodHandle mul = null;
    MethodHandle and = null;
    MethodHandle or = null;
    MethodHandle xor = null;
    MethodHandle lshl = null;
    MethodHandle lshr = null;
    MethodHandle reduceAdd = null;
    MethodHandle compareNe = null;
    MethodHandle firstTrue = null;
    MethodHandle zero = null;
    MethodHandle broadcast = null;
    if (MODULE_PRESENT) {
      try {
        Class<?> lv = Class.forName("jdk.incubator.vector.LongVector");
        Class<?> vops = Class.forName("jdk.incubator.vector.VectorOperators");
        Field spField = lv.getDeclaredField("SPECIES_PREFERRED");
        if (Modifier.isStatic(spField.getModifiers())) {
          spField.setAccessible(true);
          species = spField.get(null);
        }
        if (species != null) {
          Class<?> speciesIf = Class.forName("jdk.incubator.vector.VectorSpecies");
          Method lenM = speciesIf.getMethod("length");
          speciesLen = ((Integer) lenM.invoke(species)).intValue();
          MethodHandles.Lookup lookup = MethodHandles.publicLookup();
          fromArray = unreflectStatic(lookup, lv, "fromArray", 3);
          intoArray = unreflectInstance(lookup, lv, "intoArray", 2);
          add = unreflectInstance(lookup, lv, "add", 1);
          sub = unreflectInstance(lookup, lv, "sub", 1);
          mul = unreflectInstance(lookup, lv, "mul", 1);
          and = unreflectInstance(lookup, lv, "and", 1);
          or = unreflectInstance(lookup, lv, "or", 1);
          xor = unreflectInstance(lookup, lv, "xor", 1);
          Object addOp = field(vops, "ADD");
          Object subOp = field(vops, "SUB");
          Object lshlOp = field(vops, "LSHL");
          Object lshrOp = field(vops, "LSHR");
          lshl = unreflectLanewise(lookup, lv, lshlOp);
          lshr = unreflectLanewise(lookup, lv, lshrOp);
          reduceAdd = unreflectReduce(lookup, lv, addOp);
          zero = unreflectStatic(lookup, lv, "zero", 1);
          broadcast = unreflectStatic(lookup, lv, "broadcast", 2);
          Object neOp = field(vops, "NE");
          compareNe = unreflectCompare(lookup, lv, neOp);
          if (compareNe != null) {
            Class<?> maskClass = compareNe.type().returnType();
            firstTrue = unreflectInstance(lookup, maskClass, "firstTrue", 0);
          }
          // Cross-check: SUB is needed by the SWAR formulations; without it
          // the vector path degrades to scalar even when present.
          if (subOp == null || sub == null) {
            throw new ReflectiveOperationException("no SUB");
          }
        }
      } catch (ReflectiveOperationException | RuntimeException | LinkageError e) {
        species = null;
        speciesLen = 0;
        fromArray = null;
        intoArray = null;
        add = null;
        sub = null;
        mul = null;
        and = null;
        or = null;
        xor = null;
        lshl = null;
        lshr = null;
        reduceAdd = null;
        compareNe = null;
        firstTrue = null;
        zero = null;
        broadcast = null;
      }
    }
    SPECIES = species;
    SPECIES_LEN = speciesLen;
    MH_FROM_ARRAY = fromArray;
    MH_INTO_ARRAY = intoArray;
    MH_ADD = add;
    MH_SUB = sub;
    MH_MUL = mul;
    MH_AND = and;
    MH_OR = or;
    MH_XOR = xor;
    MH_LSHL = lshl;
    MH_LSHR = lshr;
    MH_REDUCE_ADD = reduceAdd;
    MH_COMPARE_NE = compareNe;
    MH_FIRST_TRUE = firstTrue;
    MH_ZERO = zero;
    MH_BROADCAST = broadcast;
  }

  private static Object field(Class<?> owner, String name) {
    try {
      Field f = owner.getDeclaredField(name);
      if (!Modifier.isStatic(f.getModifiers())) {
        return null;
      }
      f.setAccessible(true);
      return f.get(null);
    } catch (ReflectiveOperationException | RuntimeException e) {
      return null;
    }
  }

  private static Method findMethod(Class<?> owner, String name, int arity, boolean wantStatic) {
    for (Method m : owner.getMethods()) {
      if (!m.getName().equals(name)) {
        continue;
      }
      if (m.getParameterCount() != arity) {
        continue;
      }
      if (Modifier.isStatic(m.getModifiers()) != wantStatic) {
        continue;
      }
      return m;
    }
    return null;
  }

  private static MethodHandle unreflectStatic(MethodHandles.Lookup lookup,
      Class<?> owner, String name, int arity) {
    try {
      Method m = findMethod(owner, name, arity, true);
      if (m == null) {
        return null;
      }
      m.setAccessible(true);
      return lookup.unreflect(m);
    } catch (RuntimeException | IllegalAccessException e) {
      return null;
    }
  }

  private static MethodHandle unreflectInstance(MethodHandles.Lookup lookup,
      Class<?> owner, String name, int arity) {
    try {
      Method m = findMethod(owner, name, arity, false);
      if (m == null) {
        return null;
      }
      m.setAccessible(true);
      return lookup.unreflect(m);
    } catch (RuntimeException | IllegalAccessException e) {
      return null;
    }
  }

  private static MethodHandle unreflectLanewise(MethodHandles.Lookup lookup,
      Class<?> lv, Object op) {
    if (op == null) {
      return null;
    }
    try {
      // Prefer lanewise(Binary, int); fall back to the shiftLeft/shiftRight
      // shape when the overload set differs.
      for (Method m : lv.getMethods()) {
        if (!m.getName().equals("lanewise") || m.getParameterCount() != 2) {
          continue;
        }
        Class<?> scalar = m.getParameterTypes()[1];
        if (scalar != int.class && scalar != long.class) {
          continue;
        }
        // Return the covariant LongVector overload when present (the
        // bridge returning Vector works identically through invoke).
        if (!m.getReturnType().getSimpleName().equals("LongVector")) {
          continue;
        }
        m.setAccessible(true);
        MethodHandle base = lookup.unreflect(m);
        // Bind the operator once: (vector, count) -> vector.
        return MethodHandles.insertArguments(base, 1, op);
      }
      return null;
    } catch (RuntimeException | IllegalAccessException e) {
      return null;
    }
  }

  private static MethodHandle unreflectReduce(MethodHandles.Lookup lookup,
      Class<?> lv, Object addOp) {
    if (addOp == null) {
      return null;
    }
    try {
      Method m = findMethod(lv, "reduceLanes", 1, false);
      if (m == null || m.getReturnType() != long.class) {
        return null;
      }
      m.setAccessible(true);
      MethodHandle base = lookup.unreflect(m);
      return MethodHandles.insertArguments(base, 1, addOp);
    } catch (RuntimeException | IllegalAccessException e) {
      return null;
    }
  }

  private static MethodHandle unreflectCompare(MethodHandles.Lookup lookup,
      Class<?> lv, Object neOp) {
    if (neOp == null) {
      return null;
    }
    try {
      Method m = findMethod(lv, "compare", 2, false);
      if (m == null) {
        return null;
      }
      m.setAccessible(true);
      MethodHandle base = lookup.unreflect(m);
      return MethodHandles.insertArguments(base, 1, neOp);
    } catch (RuntimeException | IllegalAccessException e) {
      return null;
    }
  }

  /**
   * True when the incubator vector module is resolved AND every handle the
   * vector formulations need is bound. The default JVM (no {@code
   * --add-modules}) reports {@code false} with a clean {@code stderr}.
   */
  static boolean isVectorModuleActive() {
    return SPECIES != null && SPECIES_LEN > 0 && MH_FROM_ARRAY != null
        && MH_ADD != null && MH_SUB != null && MH_MUL != null
        && MH_AND != null && MH_LSHL != null && MH_LSHR != null
        && MH_REDUCE_ADD != null && MH_COMPARE_NE != null
        && MH_FIRST_TRUE != null && MH_ZERO != null && MH_BROADCAST != null;
  }

  // ---------------------------------------------------------- range checking

  private static void checkBytes(long[] words, int byteOffset, int length) {
    if (words == null) {
      throw new NullPointerException("words");
    }
    if (byteOffset < 0 || length < 0
        || (long) length > (long) words.length * 8L - (long) byteOffset) {
      throw new IndexOutOfBoundsException(
          "byteOffset=" + byteOffset + " length=" + length
              + " words=" + words.length);
    }
  }

  private static void checkWords(long[] words, int wordOffset, int wordCount) {
    if (words == null) {
      throw new NullPointerException("words");
    }
    if (wordOffset < 0 || wordCount < 0 || wordCount > words.length - wordOffset) {
      throw new IndexOutOfBoundsException(
          "wordOffset=" + wordOffset + " wordCount=" + wordCount
              + " words=" + words.length);
    }
  }

  // ---------------------------------------------------------- unsigned byte sum

  /**
   * Sum of {@code length} unsigned bytes starting at {@code byteOffset}.
   * Vector path: per-lane 8-byte SWAR sums reduced across lanes; scalar
   * path: 4-accumulator {@code int}-counted loop (C2 {@code SuperWord}
   * vectorizes the unrolled reduction to NEON {@code add.2d} / AVX2).
   */
  static long sumUnsignedBytes(long[] words, int byteOffset, int length) {
    checkBytes(words, byteOffset, length);
    if (isVectorModuleActive()) {
      try {
        return sumUnsignedBytesVector(words, byteOffset, length);
      } catch (Throwable t) {
        // Fall through to the scalar path (fail-closed, bit-identical).
      }
    }
    return sumUnsignedBytesScalar(words, byteOffset, length);
  }

  private static long sumUnsignedBytesScalar(long[] words, int byteOffset, int length) {
    int wordOff = byteOffset >>> 3;
    int headSkip = byteOffset & 7;
    int remaining = length;
    long a0 = 0;
    long a1 = 0;
    long a2 = 0;
    long a3 = 0;
    if (headSkip != 0) {
      long w = words[wordOff] >>> (headSkip * 8);
      int take = Math.min(8 - headSkip, remaining);
      for (int i = 0; i < take; i++) {
        a0 += w & 0xFFL;
        w >>>= 8;
      }
      wordOff++;
      remaining -= take;
    }
    int full = remaining >>> 3;
    int i = 0;
    int caudal = full & 3;
    int stop4 = full - caudal;
    for (; i < stop4; i += 4) {
      a0 += swarByteSum(words[wordOff + i]);
      a1 += swarByteSum(words[wordOff + i + 1]);
      a2 += swarByteSum(words[wordOff + i + 2]);
      a3 += swarByteSum(words[wordOff + i + 3]);
    }
    for (; i < full; i++) {
      a0 += swarByteSum(words[wordOff + i]);
    }
    long acc = a0 + a1 + a2 + a3;
    int tailStart = (wordOff + full) * 8;
    for (int k = 0; k < (remaining & 7); k++) {
      acc += byteAt(words, tailStart + k) & 0xFFL;
    }
    return acc;
  }

  /** Scalar 8-byte SWAR sum of the unsigned bytes in one word. */
  private static long swarByteSum(long v) {
    v = (v & MASK_LO) + ((v >>> 8) & MASK_LO);
    v = (v & MASK_MID) + ((v >>> 16) & MASK_MID);
    return ((v >>> 32) + v) & 0xFFFFFFFFL;
  }

  private static long byteAt(long[] words, int byteIndex) {
    return (words[byteIndex >>> 3] >>> ((byteIndex & 7) * 8)) & 0xFFL;
  }

  private static long sumUnsignedBytesVector(long[] words, int byteOffset, int length)
      throws Throwable {
    int lanes = SPECIES_LEN;
    int wordOff = byteOffset >>> 3;
    int headSkip = byteOffset & 7;
    int remaining = length;
    long prefix = 0;
    if (headSkip != 0) {
      long w = words[wordOff] >>> (headSkip * 8);
      int take = Math.min(8 - headSkip, remaining);
      for (int i = 0; i < take; i++) {
        prefix += w & 0xFFL;
        w >>>= 8;
      }
      wordOff++;
      remaining -= take;
    }
    int full = remaining >>> 3;
    Object acc = MH_ZERO.invoke(SPECIES);
    int i = 0;
    int bound = (full / lanes) * lanes;
    long[] buf = new long[lanes];
    for (; i < bound; i += lanes) {
      System.arraycopy(words, wordOff + i, buf, 0, lanes);
      Object v = MH_FROM_ARRAY.invoke(SPECIES, buf, 0);
      Object t0 = MH_AND.invoke(v, maskVec(MASK_LO));
      Object t1 = MH_AND.invoke(MH_LSHR.invoke(v, 8), maskVec(MASK_LO));
      Object s0 = MH_ADD.invoke(t0, t1);
      Object t2 = MH_AND.invoke(s0, maskVec(MASK_MID));
      Object t3 = MH_AND.invoke(MH_LSHR.invoke(s0, 16), maskVec(MASK_MID));
      Object s1 = MH_ADD.invoke(t2, t3);
      acc = MH_ADD.invoke(acc, s1);
    }
    long packed = (long) MH_REDUCE_ADD.invoke(acc);
    // Fold the 16/32-bit partial sums inside each lane (scalar tail of the
    // vector reduction): each lane holds (hi32_sum << 32) | lo32_sum, and
    // the lane sums cannot carry across the 32-bit boundary for any
    // int-sized length, so one shift-add finishes the reduction.
    long total = prefix + ((packed & 0xFFFFFFFFL) + (packed >>> 32));
    for (; i < full; i++) {
      total += swarByteSum(words[wordOff + i]);
    }
    int tailStart = (wordOff + full) * 8;
    for (int k = 0; k < (remaining & 7); k++) {
      total += byteAt(words, tailStart + k) & 0xFFL;
    }
    noteVectorCall();
    return total;
  }

  private static Object maskVec(long mask) throws Throwable {
    return MH_BROADCAST.invoke(SPECIES, mask);
  }

  // ---------------------------------------------------------- popcount

  /**
   * Population count over {@code wordCount} words. Vector path: SWAR
   * bit-count per lane reduced across lanes; scalar path: 4-way unrolled
   * {@link Long#bitCount} (intrinsified to a single {@code POPCNT} per
   * lane, auto-vectorized by C2 {@code SuperWord}).
   */
  static long popCountLongs(long[] words, int wordOffset, int wordCount) {
    checkWords(words, wordOffset, wordCount);
    if (isVectorModuleActive()) {
      try {
        return popCountLongsVector(words, wordOffset, wordCount);
      } catch (Throwable t) {
        // Fall through to the scalar path.
      }
    }
    return popCountLongsScalar(words, wordOffset, wordCount);
  }

  private static long popCountLongsScalar(long[] words, int wordOffset, int wordCount) {
    long a0 = 0;
    long a1 = 0;
    long a2 = 0;
    long a3 = 0;
    int i = 0;
    int stop4 = wordCount & ~3;
    for (; i < stop4; i += 4) {
      a0 += Long.bitCount(words[wordOffset + i]);
      a1 += Long.bitCount(words[wordOffset + i + 1]);
      a2 += Long.bitCount(words[wordOffset + i + 2]);
      a3 += Long.bitCount(words[wordOffset + i + 3]);
    }
    for (; i < wordCount; i++) {
      a0 += Long.bitCount(words[wordOffset + i]);
    }
    return a0 + a1 + a2 + a3;
  }

  private static long popCountLongsVector(long[] words, int wordOffset, int wordCount)
      throws Throwable {
    int lanes = SPECIES_LEN;
    Object m1 = MH_BROADCAST.invoke(SPECIES, 0x5555555555555555L);
    Object m2 = MH_BROADCAST.invoke(SPECIES, 0x3333333333333333L);
    Object m4 = MH_BROADCAST.invoke(SPECIES, 0x0F0F0F0F0F0F0F0FL);
    Object mul = MH_BROADCAST.invoke(SPECIES, ONES);
    Object acc = MH_ZERO.invoke(SPECIES);
    int i = 0;
    int bound = (wordCount / lanes) * lanes;
    long[] buf = new long[lanes];
    for (; i < bound; i += lanes) {
      System.arraycopy(words, wordOffset + i, buf, 0, lanes);
      Object v = MH_FROM_ARRAY.invoke(SPECIES, buf, 0);
      Object x = MH_SUB.invoke(v, MH_AND.invoke(MH_LSHR.invoke(v, 1), m1));
      Object y = MH_ADD.invoke(MH_AND.invoke(x, m2), MH_AND.invoke(MH_LSHR.invoke(x, 2), m2));
      Object z = MH_AND.invoke(MH_ADD.invoke(y, MH_LSHR.invoke(y, 4)), m4);
      Object c = MH_LSHR.invoke(MH_MUL.invoke(z, mul), 56);
      acc = MH_ADD.invoke(acc, c);
    }
    long total = (long) MH_REDUCE_ADD.invoke(acc);
    for (; i < wordCount; i++) {
      total += Long.bitCount(words[wordOffset + i]);
    }
    noteVectorCall();
    return total;
  }

  // ---------------------------------------------------------- word logic

  /**
   * Lane-wise {@code dst = a ^ b} over {@code wordCount} words. The scalar
   * {@code int}-counted loop is the textbook C2 {@code SuperWord} pattern
   * (emits one AVX2 {@code vpxor} / NEON {@code eor.2d} per 4/2 words);
   * the vector path binds the same operation explicitly.
   */
  static void xorLongs(long[] dst, int dstOff, long[] a, int aOff, long[] b, int bOff,
      int wordCount) {
    checkWords(dst, dstOff, wordCount);
    checkWords(a, aOff, wordCount);
    checkWords(b, bOff, wordCount);
    if (isVectorModuleActive()) {
      try {
        xorLongsVector(dst, dstOff, a, aOff, b, bOff, wordCount);
        return;
      } catch (Throwable t) {
        // Fall through to the scalar path.
      }
    }
    for (int i = 0; i < wordCount; i++) {
      dst[dstOff + i] = a[aOff + i] ^ b[bOff + i];
    }
  }

  /** Lane-wise {@code dst = a & b}. */
  static void andLongs(long[] dst, int dstOff, long[] a, int aOff, long[] b, int bOff,
      int wordCount) {
    checkWords(dst, dstOff, wordCount);
    checkWords(a, aOff, wordCount);
    checkWords(b, bOff, wordCount);
    if (isVectorModuleActive()) {
      try {
        logicLongsVector(dst, dstOff, a, aOff, b, bOff, wordCount, MH_AND);
        return;
      } catch (Throwable t) {
        // Fall through to the scalar path.
      }
    }
    for (int i = 0; i < wordCount; i++) {
      dst[dstOff + i] = a[aOff + i] & b[bOff + i];
    }
  }

  /** Lane-wise {@code dst = a | b}. */
  static void orLongs(long[] dst, int dstOff, long[] a, int aOff, long[] b, int bOff,
      int wordCount) {
    checkWords(dst, dstOff, wordCount);
    checkWords(a, aOff, wordCount);
    checkWords(b, bOff, wordCount);
    if (isVectorModuleActive()) {
      try {
        logicLongsVector(dst, dstOff, a, aOff, b, bOff, wordCount, MH_OR);
        return;
      } catch (Throwable t) {
        // Fall through to the scalar path.
      }
    }
    for (int i = 0; i < wordCount; i++) {
      dst[dstOff + i] = a[aOff + i] | b[bOff + i];
    }
  }

  private static void xorLongsVector(long[] dst, int dstOff, long[] a, int aOff,
      long[] b, int bOff, int wordCount) throws Throwable {
    logicLongsVector(dst, dstOff, a, aOff, b, bOff, wordCount, MH_XOR);
  }

  private static void logicLongsVector(long[] dst, int dstOff, long[] a, int aOff,
      long[] b, int bOff, int wordCount, MethodHandle op) throws Throwable {
    if (op == null) {
      throw new ReflectiveOperationException("no logic op");
    }
    int lanes = SPECIES_LEN;
    int i = 0;
    int bound = (wordCount / lanes) * lanes;
    long[] ba = new long[lanes];
    long[] bb = new long[lanes];
    long[] bd = new long[lanes];
    for (; i < bound; i += lanes) {
      System.arraycopy(a, aOff + i, ba, 0, lanes);
      System.arraycopy(b, bOff + i, bb, 0, lanes);
      Object va = MH_FROM_ARRAY.invoke(SPECIES, ba, 0);
      Object vb = MH_FROM_ARRAY.invoke(SPECIES, bb, 0);
      Object vd = op.invoke(va, vb);
      MH_INTO_ARRAY.invoke(vd, bd, 0);
      System.arraycopy(bd, 0, dst, dstOff + i, lanes);
      noteVectorCall();
    }
    for (; i < wordCount; i++) {
      // Scalar epilogue mirrors the caller contract for the active op.
      if (op == MH_XOR) {
        dst[dstOff + i] = a[aOff + i] ^ b[bOff + i];
      } else if (op == MH_AND) {
        dst[dstOff + i] = a[aOff + i] & b[bOff + i];
      } else {
        dst[dstOff + i] = a[aOff + i] | b[bOff + i];
      }
    }
  }

  // ---------------------------------------------------------- byte scan

  /**
   * Index of the first occurrence of {@code target} in {@code length} bytes
   * from {@code byteOffset}, or {@code -1}. Vector path: per-lane SWAR
   * zero-byte detection on the target-xored lanes with a mask {@code
   * firstTrue}; scalar path: SWAR word scan plus byte tail.
   */
  static int indexOfByte(long[] words, int byteOffset, int length, byte target) {
    checkBytes(words, byteOffset, length);
    if (isVectorModuleActive()) {
      try {
        return indexOfByteVector(words, byteOffset, length, target);
      } catch (Throwable t) {
        // Fall through to the scalar path.
      }
    }
    return indexOfByteScalar(words, byteOffset, length, target);
  }

  private static int indexOfByteScalar(long[] words, int byteOffset, int length, byte target) {
    long bcast = (target & 0xFFL) * ONES;
    int wordOff = byteOffset >>> 3;
    int headSkip = byteOffset & 7;
    int remaining = length;
    int base = byteOffset;
    if (headSkip != 0) {
      long w = words[wordOff] >>> (headSkip * 8);
      int take = Math.min(8 - headSkip, remaining);
      for (int i = 0; i < take; i++) {
        if ((byte) (w & 0xFFL) == target) {
          return base + i;
        }
        w >>>= 8;
      }
      wordOff++;
      base += take;
      remaining -= take;
    }
    int full = remaining >>> 3;
    for (int i = 0; i < full; i++) {
      long v = words[wordOff + i] ^ bcast;
      long h = (v - ONES) & ~v & HIGH;
      if (h != 0) {
        long w = words[wordOff + i];
        for (int k = 0; k < 8; k++) {
          if ((byte) (w & 0xFFL) == target) {
            return base + i * 8 + k;
          }
          w >>>= 8;
        }
      }
    }
    int tailStart = (wordOff + full) * 8;
    for (int k = 0; k < (remaining & 7); k++) {
      if ((byte) (byteAt(words, tailStart + k) & 0xFFL) == target) {
        return tailStart + k;
      }
    }
    return -1;
  }

  private static int indexOfByteVector(long[] words, int byteOffset, int length, byte target)
      throws Throwable {
    int lanes = SPECIES_LEN;
    long bcast = (target & 0xFFL) * ONES;
    Object bcastVec = MH_BROADCAST.invoke(SPECIES, bcast);
    Object onesVec = MH_BROADCAST.invoke(SPECIES, ONES);
    Object highVec = MH_BROADCAST.invoke(SPECIES, HIGH);
    Object zeroVec = MH_ZERO.invoke(SPECIES);
    Object notMask = MH_BROADCAST.invoke(SPECIES, -1L);
    int wordOff = byteOffset >>> 3;
    int headSkip = byteOffset & 7;
    int remaining = length;
    int base = byteOffset;
    if (headSkip != 0) {
      long w = words[wordOff] >>> (headSkip * 8);
      int take = Math.min(8 - headSkip, remaining);
      for (int i = 0; i < take; i++) {
        if ((byte) (w & 0xFFL) == target) {
          return base + i;
        }
        w >>>= 8;
      }
      wordOff++;
      base += take;
      remaining -= take;
    }
    int full = remaining >>> 3;
    int i = 0;
    int bound = (full / lanes) * lanes;
    long[] buf = new long[lanes];
    for (; i < bound; i += lanes) {
      System.arraycopy(words, wordOff + i, buf, 0, lanes);
      Object v = MH_FROM_ARRAY.invoke(SPECIES, buf, 0);
      Object d = MH_XOR.invoke(v, bcastVec);
      Object sub = MH_SUB.invoke(d, onesVec);
      Object not = MH_XOR.invoke(d, notMask);
      Object h = MH_AND.invoke(MH_AND.invoke(sub, not), highVec);
      Object mask = MH_COMPARE_NE.invoke(h, zeroVec);
      int first = (int) MH_FIRST_TRUE.invoke(mask);
      if (first < lanes) {
        long w = words[wordOff + i + first];
        for (int k = 0; k < 8; k++) {
          if ((byte) (w & 0xFFL) == target) {
            noteVectorCall();
            return base + (i + first) * 8 + k;
          }
          w >>>= 8;
        }
      }
    }
    for (; i < full; i++) {
      long v = words[wordOff + i] ^ bcast;
      long h = (v - ONES) & ~v & HIGH;
      if (h != 0) {
        long w = words[wordOff + i];
        for (int k = 0; k < 8; k++) {
          if ((byte) (w & 0xFFL) == target) {
            noteVectorCall();
            return base + i * 8 + k;
          }
          w >>>= 8;
        }
      }
    }
    int tailStart = (wordOff + full) * 8;
    for (int k = 0; k < (remaining & 7); k++) {
      if ((byte) (byteAt(words, tailStart + k) & 0xFFL) == target) {
        noteVectorCall();
        return tailStart + k;
      }
    }
    noteVectorCall();
    return -1;
  }
}
