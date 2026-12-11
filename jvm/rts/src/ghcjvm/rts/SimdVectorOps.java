// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.concurrent.atomic.AtomicLong;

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
 *   intrinsification). Overloads are selected by exact parameter types
 *   (never name+arity alone: {@code add}/{@code sub}/{@code mul}/{@code
 *   and}/{@code or}/{@code xor}/{@code compare} each share name+arity with
 *   a scalar shape (and {@code xor} has no direct {@code LongVector} method
 *   at all, binding through {@code lanewise}), every required handle is
 *   verified at class init by
 *   a startup self-test, and a binding miss disables the vector path once
 *   instead of throwing per call.</li>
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
 * <p>Byte order: the {@code long[]} kernels decompose bytes by shift
 * ({@code (w >>> ((i & 7) * 8)) & 0xFF}), which defines little-endian lane
 * order on every host (no endianness assumption to guard). Segment callers
 * pin little-endian explicitly ({@code JAVA_LONG_UNALIGNED} with {@code
 * ByteOrder.LITTLE_ENDIAN} in {@code NativeSegment}; {@code HEAP_WORDS_LE}
 * gates in {@code ByteArray}), so no host needs a fallback.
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
   * executed rather than the scalar fallback). One increment per completed
   * vector kernel invocation (never inside an inner loop: the old
   * {@code synchronized} per-group counter put a global monitor in the RTS
   * hot path and contended across capabilities).
   */
  private static final AtomicLong VECTOR_CALLS = new AtomicLong();

  /** Test-observable count of completed vector-path kernels. */
  static long vectorCalls() {
    return VECTOR_CALLS.get();
  }

  private static void noteVectorCall() {
    VECTOR_CALLS.incrementAndGet();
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
  /**
   * Mode bit chosen once at class init: every required handle bound AND
   * the startup self-test passed. All vector kernels consult only this bit
   * (never re-probe), so a binding miss disables the path once instead of
   * throwing per call.
   */
  private static final boolean VECTOR_USABLE;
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
        Class<?> vectorIf = Class.forName("jdk.incubator.vector.Vector");
        Class<?> speciesIf = Class.forName("jdk.incubator.vector.VectorSpecies");
        Field spField = lv.getDeclaredField("SPECIES_PREFERRED");
        if (Modifier.isStatic(spField.getModifiers())) {
          spField.setAccessible(true);
          species = spField.get(null);
        }
        if (species != null) {
          Method lenM = speciesIf.getMethod("length");
          speciesLen = ((Integer) lenM.invoke(species)).intValue();
          MethodHandles.Lookup lookup = MethodHandles.publicLookup();
          // Exact parameter types (never name+arity alone): the vector
          // overloads each share name+arity with a scalar overload.
          Class<?>[] vec1 = {vectorIf};
          Class<?>[] arrOff = {long[].class, int.class};
          fromArray = unreflectStatic(lookup, lv, "fromArray",
              new Class<?>[]{speciesIf, long[].class, int.class});
          intoArray = unreflectInstance(lookup, lv, "intoArray", arrOff);
          add = unreflectInstance(lookup, lv, "add", vec1);
          sub = unreflectInstance(lookup, lv, "sub", vec1);
          mul = unreflectInstance(lookup, lv, "mul", vec1);
          and = unreflectInstance(lookup, lv, "and", vec1);
          or = unreflectInstance(lookup, lv, "or", vec1);
          // LongVector has no direct xor method (name+arity binding used to
          // miss silently and run scalar); xor binds through lanewise with
          // the XOR operator, which keeps the (vector, vector) call shape.
          Object xorOp = field(vops, "XOR");
          xor = unreflectLanewiseVec(lookup, lv, xorOp, vectorIf);
          Object addOp = field(vops, "ADD");
          Object lshlOp = field(vops, "LSHL");
          Object lshrOp = field(vops, "LSHR");
          lshl = unreflectLanewise(lookup, lv, lshlOp);
          lshr = unreflectLanewise(lookup, lv, lshrOp);
          reduceAdd = unreflectReduce(lookup, lv, addOp);
          zero = unreflectStatic(lookup, lv, "zero", new Class<?>[]{speciesIf});
          broadcast = unreflectStatic(lookup, lv, "broadcast",
              new Class<?>[]{speciesIf, long.class});
          Object neOp = field(vops, "NE");
          compareNe = unreflectCompare(lookup, lv, neOp, vectorIf);
          if (compareNe != null) {
            Class<?> maskClass = compareNe.type().returnType();
            firstTrue = unreflectInstance(lookup, maskClass, "firstTrue", new Class<?>[0]);
          }
          // Every handle the kernels use must be bound (missing handles
          // used to degrade per call with an exception+stack-trace each
          // time); then prove the whole pipeline end to end once.
          if (fromArray == null || intoArray == null || add == null || sub == null
              || mul == null || and == null || or == null || xor == null
              || lshl == null || lshr == null || reduceAdd == null || compareNe == null
              || firstTrue == null || zero == null || broadcast == null) {
            throw new ReflectiveOperationException("unbound vector handle");
          }
          if (!selfTest(species, speciesLen, fromArray, intoArray, add, sub, mul, and, or,
              xor, lshl, lshr, reduceAdd, compareNe, firstTrue, zero, broadcast)) {
            throw new ReflectiveOperationException("vector self-test failed");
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
    // Any binding/self-test failure above nulled every handle, so one
    // non-null check covers the whole pipeline.
    VECTOR_USABLE = species != null && speciesLen > 0 && fromArray != null;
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

  /**
   * Locate an overload by exact parameter types (never name+arity alone).
   * Each wanted type must be passable in at least one direction: either the
   * declared parameter accepts our argument type ({@code declared} a
   * supertype, the normal interface-declaration shape) or the declaration
   * is a covariant override our argument type accepts. Primitive types
   * match by identity only, so {@code (Species, long)} never resolves to a
   * {@code (Species, int)} overload. A {@code null} wanted entry skips that
   * position.
   */
  private static Method findMethod(Class<?> owner, String name, Class<?>[] wantParams,
      boolean wantStatic) {
    for (Method m : owner.getMethods()) {
      if (!m.getName().equals(name)) {
        continue;
      }
      if (m.getParameterCount() != wantParams.length) {
        continue;
      }
      if (Modifier.isStatic(m.getModifiers()) != wantStatic) {
        continue;
      }
      Class<?>[] got = m.getParameterTypes();
      boolean ok = true;
      for (int i = 0; i < wantParams.length; i++) {
        if (wantParams[i] == null) {
          continue;
        }
        if (!got[i].isAssignableFrom(wantParams[i])
            && !wantParams[i].isAssignableFrom(got[i])) {
          ok = false;
          break;
        }
      }
      if (!ok) {
        continue;
      }
      return m;
    }
    return null;
  }

  private static MethodHandle unreflectStatic(MethodHandles.Lookup lookup,
      Class<?> owner, String name, Class<?>[] wantParams) {
    try {
      Method m = findMethod(owner, name, wantParams, true);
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
      Class<?> owner, String name, Class<?>[] wantParams) {
    try {
      Method m = findMethod(owner, name, wantParams, false);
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

  /**
   * Bind {@code lanewise(Binary, Vector)} with the operator bound (used for
   * xor, which has no direct {@code LongVector} method): {@code
   * this.lanewise(XOR, v)} is {@code this ^ v}. The result keeps the
   * two-vector call shape {@code (vector, vector)}.
   */
  private static MethodHandle unreflectLanewiseVec(MethodHandles.Lookup lookup,
      Class<?> lv, Object op, Class<?> vectorIf) {
    if (op == null) {
      return null;
    }
    try {
      for (Method m : lv.getMethods()) {
        if (!m.getName().equals("lanewise") || m.getParameterCount() != 2) {
          continue;
        }
        Class<?>[] ps = m.getParameterTypes();
        if (!ps[0].isInstance(op)) {
          continue;
        }
        if (!ps[1].isAssignableFrom(vectorIf) && !vectorIf.isAssignableFrom(ps[1])) {
          continue;
        }
        if (!m.getReturnType().getSimpleName().equals("LongVector")) {
          continue;
        }
        m.setAccessible(true);
        MethodHandle base = lookup.unreflect(m);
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
      // The operator must be passable as the single argument (exact-type
      // selection, not name+arity).
      Method pick = null;
      for (Method m : lv.getMethods()) {
        if (!m.getName().equals("reduceLanes") || m.getParameterCount() != 1
            || m.getReturnType() != long.class) {
          continue;
        }
        if (!m.getParameterTypes()[0].isInstance(addOp)) {
          continue;
        }
        pick = m;
        break;
      }
      if (pick == null) {
        return null;
      }
      pick.setAccessible(true);
      MethodHandle base = lookup.unreflect(pick);
      return MethodHandles.insertArguments(base, 1, addOp);
    } catch (RuntimeException | IllegalAccessException e) {
      return null;
    }
  }

  private static MethodHandle unreflectCompare(MethodHandles.Lookup lookup,
      Class<?> lv, Object neOp, Class<?> vectorIf) {
    if (neOp == null) {
      return null;
    }
    try {
      // (Comparison, Vector): the operator must be passable as the first
      // argument and a vector as the second.
      Method pick = null;
      for (Method m : lv.getMethods()) {
        if (!m.getName().equals("compare") || m.getParameterCount() != 2) {
          continue;
        }
        Class<?>[] ps = m.getParameterTypes();
        if (!ps[0].isInstance(neOp)) {
          continue;
        }
        if (!ps[1].isAssignableFrom(vectorIf) && !vectorIf.isAssignableFrom(ps[1])) {
          continue;
        }
        pick = m;
        break;
      }
      if (pick == null) {
        return null;
      }
      pick.setAccessible(true);
      MethodHandle base = lookup.unreflect(pick);
      return MethodHandles.insertArguments(base, 1, neOp);
    } catch (RuntimeException | IllegalAccessException e) {
      return null;
    }
  }

  /**
   * Startup self-test: run every bound handle through a small end-to-end
   * pipeline ({@code fromArray} through each arithmetic/logic/shift op to
   * {@code intoArray}, plus {@code zero}/{@code broadcast}/{@code
   * reduceLanes}/{@code compare}/{@code firstTrue}) and check each result
   * against the scalar formula. A wrong-overload pick that would throw on
   * every call (plus a stack-trace-building catch) instead disables the
   * vector path once here. Any {@link Throwable} fails the test; the
   * static initializer maps failure to the scalar path.
   */
  private static boolean selfTest(Object species, int lanes, MethodHandle fromArray,
      MethodHandle intoArray, MethodHandle add, MethodHandle sub, MethodHandle mul,
      MethodHandle and, MethodHandle or, MethodHandle xor, MethodHandle lshl,
      MethodHandle lshr, MethodHandle reduceAdd, MethodHandle compareNe,
      MethodHandle firstTrue, MethodHandle zero, MethodHandle broadcast) {
    try {
      if (lanes <= 0) {
        return false;
      }
      long[] src = new long[lanes];
      for (int i = 0; i < lanes; i++) {
        src[i] = 0x0102030405060708L + (long) i * 0x1010101010101010L;
      }
      long[] dst = new long[lanes];
      Object v = fromArray.invoke(species, src, 0);
      // Round-trip: intoArray(fromArray(src)) == src.
      intoArray.invoke(v, dst, 0);
      for (int i = 0; i < lanes; i++) {
        if (dst[i] != src[i]) {
          return false;
        }
      }
      Object w = fromArray.invoke(species, src, 0);
      // Each op against its scalar formula.
      checkOp(add, intoArray, dst, v, w, lanes,
          (x, y) -> x + y);
      checkOp(sub, intoArray, dst, v, w, lanes,
          (x, y) -> x - y);
      checkOp(mul, intoArray, dst, v, w, lanes,
          (x, y) -> x * y);
      checkOp(and, intoArray, dst, v, w, lanes,
          (x, y) -> x & y);
      checkOp(or, intoArray, dst, v, w, lanes,
          (x, y) -> x | y);
      checkOp(xor, intoArray, dst, v, w, lanes,
          (x, y) -> x ^ y);
      checkShift(lshl, intoArray, dst, v, lanes, true);
      checkShift(lshr, intoArray, dst, v, lanes, false);
      // zero + broadcast + reduce.
      Object z = zero.invoke(species);
      if ((long) reduceAdd.invoke(z) != 0L) {
        return false;
      }
      Object one = broadcast.invoke(species, 1L);
      if ((long) reduceAdd.invoke(one) != (long) lanes) {
        return false;
      }
      // compare NE against zero, first lane set must be found at 0
      // (src[0] is nonzero by construction).
      Object mask = compareNe.invoke(v, z);
      if ((int) firstTrue.invoke(mask) != 0) {
        return false;
      }
      Object same = compareNe.invoke(v, v);
      if ((int) firstTrue.invoke(same) != lanes) {
        return false;
      }
      return true;
    } catch (Throwable t) {
      return false;
    }
  }

  /** Scalar-formula check for one binary vector op. */
  private interface LongBinary {
    long apply(long x, long y);
  }

  private static void checkOp(MethodHandle op, MethodHandle intoArray,
      long[] dst, Object v, Object w, int lanes, LongBinary formula) throws Throwable {
    Object r = op.invoke(v, w);
    intoArray.invoke(r, dst, 0);
    long[] a = new long[lanes];
    long[] b = new long[lanes];
    // Re-read the inputs through the same pipeline (no aliasing: the op
    // must not have mutated its operands).
    intoArray.invoke(v, a, 0);
    intoArray.invoke(w, b, 0);
    for (int i = 0; i < lanes; i++) {
      if (dst[i] != formula.apply(a[i], b[i])) {
        throw new ReflectiveOperationException("self-test op mismatch");
      }
    }
  }

  /** Scalar-formula check for one shift op (shift by 8). */
  private static void checkShift(MethodHandle op, MethodHandle intoArray, long[] dst,
      Object v, int lanes, boolean left) throws Throwable {
    Object r = op.invoke(v, 8);
    intoArray.invoke(r, dst, 0);
    long[] a = new long[lanes];
    intoArray.invoke(v, a, 0);
    for (int i = 0; i < lanes; i++) {
      long want = left ? a[i] << 8 : a[i] >>> 8;
      if (dst[i] != want) {
        throw new ReflectiveOperationException("self-test shift mismatch");
      }
    }
  }

  /**
   * True when the incubator vector module resolved AND every handle the
   * vector formulations need is bound AND the startup self-test passed. The
   * default JVM (no {@code --add-modules}) reports {@code false} with a
   * clean {@code stderr}.
   */
  static boolean isVectorModuleActive() {
    return VECTOR_USABLE;
  }

  // ---------------------------------------------------------- range checking

  private static void checkBytes(long[] words, int byteOffset, int length) {
    if (words == null) {
      throw new NullPointerException("words");
    }
    if (byteOffset < 0 || length < 0
        || (long) length > (long) words.length * 8L - (long) byteOffset) {
      throw checkBytesFail(words, byteOffset, length);
    }
  }

  /** Cold range refusal (never on a hot bulk path). */
  private static IndexOutOfBoundsException checkBytesFail(
      long[] words, int byteOffset, int length) {
    return new IndexOutOfBoundsException(
        "byteOffset=" + byteOffset + " length=" + length + " words=" + words.length);
  }

  private static void checkWords(long[] words, int wordOffset, int wordCount) {
    if (words == null) {
      throw new NullPointerException("words");
    }
    if (wordOffset < 0 || wordCount < 0 || wordCount > words.length - wordOffset) {
      throw checkWordsFail(words, wordOffset, wordCount);
    }
  }

  /** Cold range refusal (never on a hot bulk path). */
  private static IndexOutOfBoundsException checkWordsFail(
      long[] words, int wordOffset, int wordCount) {
    return new IndexOutOfBoundsException(
        "wordOffset=" + wordOffset + " wordCount=" + wordCount + " words=" + words.length);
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
        // Never swallow or retry Errors (notably OutOfMemoryError from
        // vector boxing and StackOverflowError from adapter frames): the
        // startup self-test already proved the handle pipeline, so an
        // Error here is a genuine resource failure, not a binding miss.
        if (t instanceof Error e) {
          throw e;
        }
        // Fail-closed to the bit-identical scalar path.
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
    // S2-1: the per-lane SWAR value packs two 32-bit partial sums
    // ((hi32 << 32) | lo32), each growing by up to 2040 per word; folding
    // them into one 64-bit lane accumulator would carry across the 32-bit
    // boundary after ~4.2M words (~34 MiB of 0xFF) and corrupt the total.
    // Instead the low and high halves accumulate in separate 64-bit lane
    // accumulators (each bounded by lanes * 2040 * words, far below 2^63
    // for any int-sized slice), and the two 64-bit reductions add exactly.
    Object maskLo = MH_BROADCAST.invoke(SPECIES, MASK_LO);
    Object maskMid = MH_BROADCAST.invoke(SPECIES, MASK_MID);
    Object mask32 = MH_BROADCAST.invoke(SPECIES, 0xFFFFFFFFL);
    Object accLo = MH_ZERO.invoke(SPECIES);
    Object accHi = MH_ZERO.invoke(SPECIES);
    int i = 0;
    int bound = (full / lanes) * lanes;
    for (; i < bound; i += lanes) {
      Object v = MH_FROM_ARRAY.invoke(SPECIES, words, wordOff + i);
      Object t0 = MH_AND.invoke(v, maskLo);
      Object t1 = MH_AND.invoke(MH_LSHR.invoke(v, 8), maskLo);
      Object s0 = MH_ADD.invoke(t0, t1);
      Object t2 = MH_AND.invoke(s0, maskMid);
      Object t3 = MH_AND.invoke(MH_LSHR.invoke(s0, 16), maskMid);
      Object s1 = MH_ADD.invoke(t2, t3);
      accLo = MH_ADD.invoke(accLo, MH_AND.invoke(s1, mask32));
      accHi = MH_ADD.invoke(accHi, MH_LSHR.invoke(s1, 32));
    }
    long total = prefix
        + (long) MH_REDUCE_ADD.invoke(accLo)
        + (long) MH_REDUCE_ADD.invoke(accHi);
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
        // Never swallow or retry Errors (notably OutOfMemoryError from
        // vector boxing and StackOverflowError from adapter frames): the
        // startup self-test already proved the handle pipeline, so an
        // Error here is a genuine resource failure, not a binding miss.
        if (t instanceof Error e) {
          throw e;
        }
        // Fail-closed to the bit-identical scalar path.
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
    for (; i < bound; i += lanes) {
      Object v = MH_FROM_ARRAY.invoke(SPECIES, words, wordOffset + i);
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
   * True when two same-array word windows overlap. Different arrays never
   * alias, so only identity implies a possible overlap. Offsets and lengths
   * are pre-validated by {@link #checkWords}, so the additions cannot
   * overflow.
   */
  private static boolean windowsOverlap(long[] x, int xOff, long[] y, int yOff, int len) {
    if (len <= 0 || x != y) {
      return false;
    }
    return xOff < yOff + len && yOff < xOff + len;
  }

  /** True when two windows are the identical range (ordered either way). */
  private static boolean windowsIdentical(long[] x, int xOff, long[] y, int yOff) {
    return x == y && xOff == yOff;
  }

  /**
   * S2-3: true when a destination window partially overlaps a source window
   * (overlapping but not identical). The vector path buffers a full lane
   * group before writing, so a partial overlap would read already-written
   * lanes and diverge from the ordered scalar loop (and from vector/scalar
   * mode selection). Disjoint and identical windows are safe in both modes:
   * identical windows read each lane group before writing it, in order.
   */
  private static boolean partialOverlap(long[] dst, int dstOff, long[] a, int aOff,
      long[] b, int bOff, int wordCount) {
    if (wordCount <= 0) {
      return false;
    }
    if (windowsOverlap(dst, dstOff, a, aOff, wordCount)
        && !windowsIdentical(dst, dstOff, a, aOff)) {
      return true;
    }
    return windowsOverlap(dst, dstOff, b, bOff, wordCount)
        && !windowsIdentical(dst, dstOff, b, bOff);
  }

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
    // S2-2/S2-3: a partial overlap takes the ordered scalar loop directly
    // (no vector attempt, no retry that could double-apply after writes);
    // otherwise a mid-kernel Exception retries safely (disjoint sources are
    // intact; identical windows fail, if at all, before the first write,
    // because every group runs the same proven handle pipeline).
    if (isVectorModuleActive() && !partialOverlap(dst, dstOff, a, aOff, b, bOff, wordCount)) {
      try {
        xorLongsVector(dst, dstOff, a, aOff, b, bOff, wordCount);
        return;
      } catch (Throwable t) {
        // Never swallow or retry Errors: propagate (see above).
        if (t instanceof Error e) {
          throw e;
        }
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
    if (isVectorModuleActive() && !partialOverlap(dst, dstOff, a, aOff, b, bOff, wordCount)) {
      try {
        logicLongsVector(dst, dstOff, a, aOff, b, bOff, wordCount, MH_AND);
        return;
      } catch (Throwable t) {
        // Never swallow or retry Errors: propagate (see above).
        if (t instanceof Error e) {
          throw e;
        }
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
    if (isVectorModuleActive() && !partialOverlap(dst, dstOff, a, aOff, b, bOff, wordCount)) {
      try {
        logicLongsVector(dst, dstOff, a, aOff, b, bOff, wordCount, MH_OR);
        return;
      } catch (Throwable t) {
        // Never swallow or retry Errors: propagate (see above).
        if (t instanceof Error e) {
          throw e;
        }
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
    for (; i < bound; i += lanes) {
      // Chunk reads precede chunk writes (fromArray binds the source lanes
      // before intoArray stores), so disjoint and identical windows match
      // the ordered scalar loop exactly.
      Object va = MH_FROM_ARRAY.invoke(SPECIES, a, aOff + i);
      Object vb = MH_FROM_ARRAY.invoke(SPECIES, b, bOff + i);
      Object vd = op.invoke(va, vb);
      MH_INTO_ARRAY.invoke(vd, dst, dstOff + i);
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
    noteVectorCall();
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
        // Never swallow or retry Errors (notably OutOfMemoryError from
        // vector boxing and StackOverflowError from adapter frames): the
        // startup self-test already proved the handle pipeline, so an
        // Error here is a genuine resource failure, not a binding miss.
        if (t instanceof Error e) {
          throw e;
        }
        // Fail-closed to the bit-identical scalar path.
      }
    }
    return indexOfByteScalar(words, byteOffset, length, target);
  }

  private static int indexOfByteScalar(long[] words, int byteOffset, int length, byte target) {
    // W286-e11: one SWAR hit test per word in every lane, including the
    // unaligned head and the partial tail word; the hit byte is decoded
    // with a single trailing-zero count instead of a per-byte recheck.
    // Head/tail hits are masked to the valid byte count, so lanes past
    // the span never report. Zero allocation: locals only.
    long bcast = (target & 0xFFL) * ONES;
    int wordOff = byteOffset >>> 3;
    int headSkip = byteOffset & 7;
    int remaining = length;
    int base = byteOffset;
    if (headSkip != 0) {
      long v = (words[wordOff] >>> (headSkip * 8)) ^ bcast;
      int take = Math.min(8 - headSkip, remaining);
      long h = ((v - ONES) & ~v & HIGH) & ((1L << (take << 3)) - 1L);
      if (h != 0) {
        return base + (Long.numberOfTrailingZeros(h) >>> 3);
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
        return base + i * 8 + (Long.numberOfTrailingZeros(h) >>> 3);
      }
    }
    int tail = remaining & 7;
    if (tail != 0) {
      // checkBytes proved at least one valid byte in this word, so the
      // whole-word load is in bounds; mask the hit to the tail bytes.
      long v = words[wordOff + full] ^ bcast;
      long h = ((v - ONES) & ~v & HIGH) & ((1L << (tail << 3)) - 1L);
      if (h != 0) {
        return base + full * 8 + (Long.numberOfTrailingZeros(h) >>> 3);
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
    for (; i < bound; i += lanes) {
      Object v = MH_FROM_ARRAY.invoke(SPECIES, words, wordOff + i);
      Object d = MH_XOR.invoke(v, bcastVec);
      Object sub = MH_SUB.invoke(d, onesVec);
      Object not = MH_XOR.invoke(d, notMask);
      Object h = MH_AND.invoke(MH_AND.invoke(sub, not), highVec);
      Object mask = MH_COMPARE_NE.invoke(h, zeroVec);
      int first = (int) MH_FIRST_TRUE.invoke(mask);
      if (first < lanes) {
        long hv = words[wordOff + i + first] ^ bcast;
        long hh = (hv - ONES) & ~hv & HIGH;
        if (hh != 0) {
          noteVectorCall();
          return base + (i + first) * 8 + (Long.numberOfTrailingZeros(hh) >>> 3);
        }
      }
    }
    for (; i < full; i++) {
      long v = words[wordOff + i] ^ bcast;
      long h = (v - ONES) & ~v & HIGH;
      if (h != 0) {
        noteVectorCall();
        return base + i * 8 + (Long.numberOfTrailingZeros(h) >>> 3);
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
