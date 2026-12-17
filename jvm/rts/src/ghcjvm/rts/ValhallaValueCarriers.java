// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.invoke.MethodHandles;
import java.lang.reflect.Modifier;
import java.util.Set;

/**
 * Wave 33B Project Valhalla value carriers and Graal PEA scalarization
 * helpers (JEP 401).
 *
 * <p>Two tiers, same shapes:
 *
 * <ol>
 *   <li>Standard Temurin/GraalVM 25: {@code final} carrier classes with
 *       {@code final} fields and tiny constructors ({@link W1}, {@link W2},
 *       {@link R1}, {@link R2}, {@link PapW1}, {@link PapR1}). They are
 *       zero-escape PEA-friendly: a non-escaping carrier on a hot branch
 *       scalar-replaces even when a cold branch escapes, so the FFT
 *       butterfly inner loop passes {@code Complex Double} components in
 *       registers instead of boxing them.</li>
 *   <li>Opt-in Valhalla preview: the same fixed shapes synthesized as {@code
 *       value class} bytecode (classfile {@code v69.65535} via {@code
 *       java.lang.classfile} plus {@code Lookup#defineHiddenClass}),
 *       flattening {@code Con[]} arrays contiguously in L1 cache.</li>
 * </ol>
 *
 * <p>Identity-sensitive closures never flatten: {@code StableName#}-keyed
 * types (and the other mutable/token identities in {@link
 * #IDENTITY_SENSITIVE_KEYS}) are refused by {@link
 * #requireValueCarrier(String)} and stay boxed, so {@code StableName}
 * equality keeps heap-object identity (GHC) semantics.
 */
public final class ValhallaValueCarriers {
  private ValhallaValueCarriers() {}

  // ---------------------------------------------------------- PEA carriers

  /** Fixed-shape word carrier 1 (e.g. packed {@code Complex Double} real lane). */
  public static final class W1 {
    public final long w0;

    /** @param w0 the word lane. */
    public W1(long w0) {
      this.w0 = w0;
    }
  }

  /** Fixed-shape word carrier 2 (e.g. packed {@code Complex Double}). */
  public static final class W2 {
    public final long w0;
    public final long w1;

    /** @param w0 first word lane @param w1 second word lane. */
    public W2(long w0, long w1) {
      this.w0 = w0;
      this.w1 = w1;
    }
  }

  /** Fixed-shape reference carrier 1 (e.g. {@code Maybe Int} payload). */
  public static final class R1 {
    public final Object r0;

    /** @param r0 the reference lane (null is a legitimate payload). */
    public R1(Object r0) {
      this.r0 = r0;
    }
  }

  /** Fixed-shape reference carrier 2. */
  public static final class R2 {
    public final Object r0;
    public final Object r1;

    /** @param r0 first reference lane @param r1 second reference lane. */
    public R2(Object r0, Object r1) {
      this.r0 = r0;
      this.r1 = r1;
    }
  }

  /** Fixed-shape partial-application carrier: function plus one word lane. */
  public static final class PapW1 {
    public final Object fun;
    public final long w0;

    /** @param fun the function closure @param w0 the word lane. */
    public PapW1(Object fun, long w0) {
      this.fun = fun;
      this.w0 = w0;
    }
  }

  /** Fixed-shape partial-application carrier: function plus one reference lane. */
  public static final class PapR1 {
    public final Object fun;
    public final Object r0;

    /** @param fun the function closure @param r0 the reference lane. */
    public PapR1(Object fun, Object r0) {
      this.fun = fun;
      this.r0 = r0;
    }
  }

  /** @param w0 the word lane @return a {@link W1} carrier. */
  public static W1 conW1(long w0) {
    return new W1(w0);
  }

  /** @return a {@link W2} carrier. */
  public static W2 conW2(long w0, long w1) {
    return new W2(w0, w1);
  }

  /** @param r0 the reference lane @return an {@link R1} carrier. */
  public static R1 conR1(Object r0) {
    return new R1(r0);
  }

  /** @return an {@link R2} carrier. */
  public static R2 conR2(Object r0, Object r1) {
    return new R2(r0, r1);
  }

  /** @return a {@link PapW1} carrier. */
  public static PapW1 papW1(Object fun, long w0) {
    return new PapW1(fun, w0);
  }

  /** @return a {@link PapR1} carrier. */
  public static PapR1 papR1(Object fun, Object r0) {
    return new PapR1(fun, r0);
  }

  // ------------------------------------------------------- Complex Double

  /** @return the {@code Complex Double} packed as raw long bits. */
  public static W2 packComplex(double re, double im) {
    return new W2(Double.doubleToRawLongBits(re), Double.doubleToRawLongBits(im));
  }

  /** @return the real component of a packed {@code Complex Double}. */
  public static double complexRe(W2 c) {
    return Double.longBitsToDouble(c.w0);
  }

  /** @return the imaginary component of a packed {@code Complex Double}. */
  public static double complexIm(W2 c) {
    return Double.longBitsToDouble(c.w1);
  }

  /**
   * One FFT butterfly step over packed carriers: {@code ({@code a+b},
   * {@code a-b})}. Scalar and allocation-free on the values (the two-cell
   * result array is the caller's); hot non-escaping uses scalar-replace.
   *
   * @param a first packed input @param b second packed input
   * @param out length-2 scratch receiving {@code {sum, diff}}
   */
  public static void butterfly(W2 a, W2 b, W2[] out) {
    // W305: validate the whole output span before any write, so a short
    // scratch array refuses with out untouched (no partial {sum} write).
    if (out == null || out.length < 2) {
      throw butterflyOutFailure(out);
    }
    double ar = complexRe(a);
    double ai = complexIm(a);
    double br = complexRe(b);
    double bi = complexIm(b);
    out[0] = packComplex(ar + br, ai + bi);
    out[1] = packComplex(ar - br, ai - bi);
  }

  /**
   * Flatten an interleaved {@code [re0, im0, re1, im1, ...]} array into a
   * contiguous carrier array (the L1-friendly Valhalla layout preview).
   */
  public static W2[] flattenComplexArray(double[] interleaved) {
    if (interleaved.length % 2 != 0) {
      throw new IllegalArgumentException("interleaved complex array must have even length");
    }
    W2[] out = new W2[interleaved.length / 2];
    for (int i = 0; i < out.length; i++) {
      out[i] = packComplex(interleaved[2 * i], interleaved[2 * i + 1]);
    }
    return out;
  }

  /** Inverse of {@link #flattenComplexArray}: exact round-trip. */
  public static double[] unflattenComplexArray(W2[] packed) {
    // W305: packed.length * 2 overflows int past 2^30 lanes; refuse before
    // the doubling wraps into a too-small (then faulting) allocation.
    if (packed.length > Integer.MAX_VALUE / 2) {
      throw unflattenOverflowFailure(packed.length);
    }
    double[] out = new double[packed.length * 2];
    for (int i = 0; i < packed.length; i++) {
      out[2 * i] = complexRe(packed[i]);
      out[2 * i + 1] = complexIm(packed[i]);
    }
    return out;
  }

  // ------------------------------------------------------------- Maybe Int

  /** @return a {@code Just}-like carrier holding the word. */
  public static R1 maybeJust(long value) {
    return new R1(Long.valueOf(value));
  }

  /** @return a {@code Nothing}-like carrier (null payload). */
  public static R1 maybeNothing() {
    return new R1(null);
  }

  /** @return the payload, or null for {@code Nothing}. */
  public static Long maybeValue(R1 maybe) {
    Object payload = maybe.r0;
    return payload instanceof Long l ? l : null;
  }

  // ------------------------------------------------------- identity guard

  /**
   * Type keys that must never flatten into a value carrier: duplicating
   * them by value would break heap-object identity or token uniqueness.
   * {@code StableName#} is the headline case (StableName equality is
   * same-object identity); the mutable-cell and token primops ride along
   * because copying them would fork observable state.
   */
  public static final Set<String> IDENTITY_SENSITIVE_KEYS = Set.of(
      "StableName#", "StableName", "makeStableName#", "stableName#",
      "MVar#", "TVar#", "MutVar#", "Weak#", "StablePtr#", "ThreadId#");

  /** True when a type key must stay boxed (never a value carrier). */
  public static boolean isIdentitySensitive(String typeKey) {
    if (typeKey == null) {
      return true;
    }
    if (IDENTITY_SENSITIVE_KEYS.contains(typeKey)) {
      return true;
    }
    return typeKey.contains("StableName") || typeKey.contains("stableName");
  }

  /**
   * Fail closed when a type key must stay boxed.
   *
   * @throws IllegalArgumentException when {@code typeKey} is identity-sensitive
   */
  public static void requireValueCarrier(String typeKey) {
    if (isIdentitySensitive(typeKey)) {
      throw refuseIdentityFail(typeKey);
    }
  }

  /**
   * Cold identity refusal (See Note [B3 Vec Spec Inline Budget] in
   * SpeculationProfiler): keeps the guard itself concat-free.
   */
  private static IllegalArgumentException refuseIdentityFail(String typeKey) {
    return new IllegalArgumentException(
        "REFUSED: identity-sensitive type may not flatten: " + typeKey);
  }

  // --------------------------------------------- Valhalla preview synthesis

  /** Class-file minor version marking Valhalla preview ({@code V_PREVIEW}). */
  public static final int PREVIEW_MINOR = 65535;

  /** Class-file major version of Java 25. */
  public static final int CLASS_MAJOR_JAVA25 = 69;

  /**
   * Class access-flag bit shared by {@code ACC_SUPER} (identity classes)
   * and {@code ACC_IDENTITY} (JEP 401): set means identity, clear means
   * value. A Valhalla value carrier clears it.
   */
  private static final int ACC_SUPER_OR_IDENTITY = 0x0020;

  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final ClassDesc CD_LONG = java.lang.constant.ConstantDescs.CD_long;
  private static final ClassDesc CD_VOID = java.lang.constant.ConstantDescs.CD_void;

  /**
   * Standard (non-preview) carrier bytes: a {@code final} class with the
   * requested fixed shape, built with {@code java.lang.classfile}.
   *
   * @param internalName slash-separated class name (hidden-class renamed)
   * @param words number of {@code long} lanes ({@code w0..})
   * @param refs number of {@code Object} lanes ({@code r0..})
   */
  public static byte[] standardCarrierBytes(String internalName, int words, int refs) {
    if (words < 0 || refs < 0 || words + refs == 0 || words + refs > 4) {
      throw new IllegalArgumentException("carrier needs 1..4 lanes");
    }
    ClassDesc self = ClassDesc.ofInternalName(internalName);
    return ClassFile.of().build(self, builder -> {
      builder.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER | ClassFile.ACC_FINAL);
      builder.withSuperclass(CD_OBJECT);
      for (int i = 0; i < words; i++) {
        builder.withField("w" + i, CD_LONG,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL);
      }
      for (int i = 0; i < refs; i++) {
        builder.withField("r" + i, CD_OBJECT,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL);
      }
      // Built with of(...), never ofDescriptor: ofDescriptor string
      // parsing hits a Temurin 25.0.3 ConstantDescs clinit-order fault on
      // first touch.
      java.lang.constant.ClassDesc[] params = new java.lang.constant.ClassDesc[words + refs];
      for (int i = 0; i < words; i++) {
        params[i] = CD_LONG;
      }
      for (int i = 0; i < refs; i++) {
        params[words + i] = CD_OBJECT;
      }
      builder.withMethodBody("<init>",
          java.lang.constant.MethodTypeDesc.of(CD_VOID, params),
          ClassFile.ACC_PUBLIC, code -> {
            code.aload(0);
            code.invokespecial(CD_OBJECT, "<init>",
                java.lang.constant.MethodTypeDesc.of(CD_VOID));
            int slot = 1;
            for (int i = 0; i < words; i++) {
              code.aload(0);
              code.lload(slot);
              code.putfield(self, "w" + i, CD_LONG);
              slot += 2;
            }
            for (int i = 0; i < refs; i++) {
              code.aload(0);
              code.aload(slot);
              code.putfield(self, "r" + i, CD_OBJECT);
              slot += 1;
            }
            code.return_();
          });
    });
  }

  /**
   * Valhalla preview carrier bytes: {@link #standardCarrierBytes} patched
   * to {@code v69.65535} with the identity bit cleared (a {@code value
   * class} marker). Pure bytes: defining them requires preview mode (see
   * {@link #defineCarrier}).
   */
  public static byte[] previewCarrierBytes(String internalName, int words, int refs) {
    byte[] bytes = standardCarrierBytes(internalName, words, refs).clone();
    bytes[4] = (byte) 0xFF;
    bytes[5] = (byte) 0xFF;
    int flags = accessFlagsOffset(bytes);
    bytes[flags + 1] = (byte) (bytes[flags + 1] & ~ACC_SUPER_OR_IDENTITY);
    return bytes;
  }

  /**
   * The carrier bytes for this JVM: preview {@code value class} bytes when
   * {@link #isPreviewActive()}, otherwise the graceful standard carrier.
   */
  public static byte[] valueCarrierBytes(String internalName, int words, int refs) {
    if (isPreviewActive()) {
      return previewCarrierBytes(internalName, words, refs);
    }
    return standardCarrierBytes(internalName, words, refs);
  }

  /**
   * Locate the {@code access_flags} u2 by walking the constant pool
   * (test affordance for the preview value-class bit assertion).
   */
  public static int accessFlagsOffset(byte[] bytes) {
    int count = ((bytes[8] & 0xFF) << 8) | (bytes[9] & 0xFF);
    int pos = 10;
    for (int i = 1; i < count; i++) {
      int tag = bytes[pos++] & 0xFF;
      switch (tag) {
        case 1 -> {
          int len = ((bytes[pos] & 0xFF) << 8) | (bytes[pos + 1] & 0xFF);
          pos += 2 + len;
        }
        case 3, 4 -> pos += 4;
        case 5, 6 -> {
          pos += 8;
          i++;
        }
        case 7, 8, 16, 19, 20 -> pos += 2;
        case 9, 10, 11, 12, 17, 18 -> pos += 4;
        case 15 -> pos += 3;
        default -> throw badTagFail(tag);
      }
    }
    return pos;
  }

  private static volatile Boolean previewActive;

  /**
   * True when this JVM accepts Valhalla value classes: probed once by
   * defining a hidden {@code v69.65535} identity-free class and asking
   * {@code Class#isValue} (via reflection for older releases). No system
   * properties are read.
   */
  public static boolean isPreviewActive() {
    Boolean cached = previewActive;
    if (cached != null) {
      return cached;
    }
    synchronized (ValhallaValueCarriers.class) {
      cached = previewActive;
      if (cached == null) {
        cached = probePreview();
        previewActive = cached;
      }
      return cached;
    }
  }

  private static boolean probePreview() {
    try {
      byte[] bytes = previewCarrierBytes("ghcjvm/rts/ValhallaProbeW1", 1, 0);
      Class<?> carrier = defineHidden(MethodHandles.lookup(), bytes, true);
      if (carrier == null) {
        return false;
      }
      try {
        java.lang.reflect.Method isValue = Class.class.getMethod("isValue");
        return Boolean.TRUE.equals(isValue.invoke(carrier));
      } catch (NoSuchMethodException e) {
        return true;
      }
    } catch (Throwable t) {
      return false;
    }
  }

  /**
   * Define carrier bytes as a hidden class, or null when the JVM refuses
   * them (the graceful non-preview fallback: callers keep the standard
   * {@link W1}/{@link W2}/{@link R1}/{@link R2} carriers).
   */
  public static Class<?> defineCarrier(
      MethodHandles.Lookup lookup, byte[] bytes, boolean initialize) {
    try {
      return defineHidden(lookup, bytes, initialize);
    } catch (LinkageError | IllegalArgumentException | SecurityException
        | ReflectiveOperationException e) {
      return null;
    } catch (Throwable t) {
      if (t instanceof InterruptedException) {
        Thread.currentThread().interrupt();
      }
      return null;
    }
  }

  /**
   * Hidden-class definition across the JDK 25 {@code
   * Lookup#defineHiddenClass} return-type change (older releases return
   * the hidden {@code Class}; newer releases return the defining {@code
   * Lookup}, whose {@code lookupClass()} is the hidden class). Resolved
   * reflectively so this file compiles back to the pre-change shape and
   * runs on either; a refusal (old release, missing preview) surfaces as
   * the underlying {@code LinkageError}, wrapped or not.
   */
  private static Class<?> defineHidden(
      MethodHandles.Lookup lookup, byte[] bytes, boolean initialize) throws Throwable {
    java.lang.reflect.Method definer = hiddenDefiner();
    Object result;
    if (definer.getParameterCount() == 3) {
      Object emptyOptions = java.lang.reflect.Array.newInstance(
          definer.getParameterTypes()[2].getComponentType(), 0);
      result = definer.invoke(lookup, bytes, initialize, emptyOptions);
    } else {
      result = definer.invoke(lookup, bytes, initialize);
    }
    if (result instanceof Class<?> defined) {
      return defined;
    }
    if (result instanceof MethodHandles.Lookup definedLookup) {
      return definedLookup.lookupClass();
    }
    throw defineHiddenFail(result);
  }

  /**
   * Cold constant-pool refusal (See Note [B3 Vec Spec Inline Budget] in
   * SpeculationProfiler): keeps the pool walk concat-free.
   */
  private static IllegalArgumentException butterflyOutFailure(W2[] out) {
    return new IllegalArgumentException(
        "butterfly output needs length >= 2, got " + (out == null ? "null" : out.length));
  }

  private static IllegalArgumentException unflattenOverflowFailure(int length) {
    return new IllegalArgumentException("unflattenComplexArray length overflow: " + length);
  }

  private static IllegalArgumentException badTagFail(int tag) {
    return new IllegalArgumentException("bad constant-pool tag " + tag);
  }

  /**
   * Cold hidden-class refusal (See Note [B3 Vec Spec Inline Budget] in
   * SpeculationProfiler): keeps the define path concat-free.
   */
  private static IllegalStateException defineHiddenFail(Object result) {
    return new IllegalStateException(
        "defineHiddenClass returned " + (result == null ? "null" : result.getClass()));
  }

  /** The sharpest {@code defineHiddenClass} overload this JVM offers. */
  private static java.lang.reflect.Method hiddenDefiner()
      throws ReflectiveOperationException {
    try {
      Class<?> option =
          Class.forName("java.lang.invoke.MethodHandles$Lookup$ClassOption");
      Class<?> options = java.lang.reflect.Array.newInstance(option, 0).getClass();
      return MethodHandles.Lookup.class.getMethod(
          "defineHiddenClass", byte[].class, boolean.class, options);
    } catch (ClassNotFoundException | NoSuchMethodException e) {
      return MethodHandles.Lookup.class.getMethod(
          "defineHiddenClass", byte[].class, boolean.class);
    }
  }

  /**
   * PEA-friendliness probe for tests: a carrier class must be {@code
   * final} with all-{@code final} instance fields and no static mutable
   * state, so a non-escaping allocation has nothing observable to keep it
   * alive.
   */
  public static boolean isPeaFriendly(Class<?> carrier) {
    if (!Modifier.isFinal(carrier.getModifiers()) || carrier.isInterface()) {
      return false;
    }
    for (java.lang.reflect.Field f : carrier.getDeclaredFields()) {
      if (!Modifier.isStatic(f.getModifiers()) && !Modifier.isFinal(f.getModifiers())) {
        return false;
      }
      if (Modifier.isStatic(f.getModifiers()) && !Modifier.isFinal(f.getModifiers())) {
        return false;
      }
    }
    return true;
  }
}
