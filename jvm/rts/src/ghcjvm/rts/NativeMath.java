// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Narrow native-libm facade for the 34 foreign math primops (Goal 0024 W1).
 *
 * <p>Each facade method is a bit-transparent lane adapter over one scalar C
 * library call: the caller passes raw IEEE-754 bits in a word lane and gets
 * raw result bits back. {@code Double#} travels as the full 64 bits;
 * {@code Float#} travels in the low 32 bits with the high 32 ignored on
 * input and zero on output. There are no range checks, NaN guards, result
 * canonicalizations, or fallback paths anywhere in this class: the lanes
 * transport raw bits to the downcall and back, and whatever the host libm
 * returns (as observed through that raw-bit transport) is what the caller
 * observes. One transport limit is explicit: Java/FFM floating transport
 * is not guaranteed to preserve the signaling bit, so a signaling-NaN lane
 * value may be quieted before libm observes it; sNaN outcomes are
 * observation-only and no sNaN bit-compatibility is claimed.
 *
 * <p>Frozen 34-symbol table (stem order follows the pinned GHC
 * {@code MO_F64_*}/{@code MO_F32_*} lowering; each stem binds the double
 * symbol then the single-precision symbol):
 * {@code exp, expf, expm1, expm1f, log, logf, log1p, log1pf, pow, powf,
 * sin, sinf, cos, cosf, tan, tanf, asin, asinf, acos, acosf, atan, atanf,
 * sinh, sinhf, cosh, coshf, tanh, tanhf, asinh, asinhf, acosh, acoshf,
 * atanh, atanhf}. Unary descriptors are {@code (f64)->f64} /
 * {@code (f32)->f32}; {@code pow}/{@code powf} are {@code (f64,f64)->f64} /
 * {@code (f32,f32)->f32}. See {@link #symbolTable()} for the exact frozen
 * rows. The float lane always calls the true binary32 entry point; there
 * is no widen-compute-narrow path.
 *
 * <p>Profile selection is explicit and immutable per JVM. The default is
 * the pure profile, in which every facade entry and {@link #symbolAddress}
 * refuses loudly ({@code IllegalStateException} with a {@code REFUSED}
 * prefix): there is deliberately no {@code Math}/{@code StrictMath}
 * fallback, silent or otherwise. {@link #selectNativeProfile()} performs
 * the one-way transition: it binds {@link #LIBRARY_PATH} explicitly and
 * resolves all 34 symbols, or fails closed leaving the pure profile in
 * force. Selection is idempotent; there is no deselect.
 *
 * <p>Visibility confinement: only the 34 operand lane methods are public,
 * for the emitter's {@code invokestatic} call sites. Profile selection,
 * the native-access gate, the frozen symbol metadata, the profile flag,
 * and the address accessor are package-private: trusted in-package
 * callers only (startup selection and the same-package probe). This is
 * load-bearing because the guest-code loader validates class names, not
 * members: a public selector would be reachable from guest bytecode and
 * would defeat PURE-profile refusal.
 *
 * <p>Native-access gate: selection first requires JVM native access for
 * this module and refuses loudly ({@code IllegalStateException} with a
 * {@code REFUSED} prefix) without the grant — never warning-only. The
 * refusal happens before any library load is attempted, so it is
 * independent of host library visibility. Restricted-call denials raised
 * as {@code IllegalCallerException} are likewise mapped to {@code REFUSED}.
 *
 * <p>Binding discipline: explicit {@link SymbolLookup#libraryLookup(String,
 * Arena)} against the absolute path only. The {@code String} overload
 * passes the name verbatim to the loader ({@code RawNativeLibraries.load}
 * reaches {@code load0} with no {@code toRealPath}), while the {@code Path}
 * overload canonicalizes first and fails for dyld-cache-only entries such
 * as {@code /usr/lib/libSystem.B.dylib}. No {@code defaultLookup}, no
 * global search fallback, no arbitrary libraries, no JNI, no
 * {@code Unsafe}, no private APIs, no generated shim. The lookup arena is
 * the global arena (JVM lifetime, never closed). Downcalls bind with
 * {@code Linker.Option.critical(false)} (W19-1; safe fallback to a plain
 * downcall when the option is unavailable): every facade is a pure scalar
 * leaf (no blocking, no upcalls into Haskell, descriptors carry only
 * {@code double}/{@code float} with no heap access), and Haskell
 * {@code Double#}/{@code Float#} primops never read C errno, so no errno or
 * floating-point state capture is combined with the call. Native errno and
 * the floating-point environment are neither
 * read nor preserved; primop results expose neither, and no native-state
 * parity beyond the returned value bits is promised.
 *
 * <p>Call semantics mirror the pinned GHC foreign call: unsafe,
 * synchronous, capability retained, no park/release, no roots or callbacks
 * (scalar value calls need none). The facade is pure and stateless, so the
 * emitter-side aliasing rule ("load all argument lanes before any aliased
 * result store") is satisfied by loading both word lanes before the call;
 * the facade itself takes and returns by value.
 *
 * <p>Runtime requirements: the host must provide {@link #LIBRARY_PATH}
 * (Darwin libSystem), and the JVM must grant native access to the unnamed
 * module ({@code --enable-native-access=ALL-UNNAMED}). Without the grant,
 * selection refuses via the gate instead of binding. Observed bits are
 * valid only for the recorded host OS/library identity; nothing here pins
 * cross-host or post-upgrade exactness.
 */
public final class NativeMath {
  private NativeMath() {}

  /** Absolute host path of the native libm provider. Frozen. Package-private. */
  static final String LIBRARY_PATH = "/usr/lib/libSystem.B.dylib";

  /**
   * Frozen binding rows, {@code symbol:carrier:arity}. Index order is the
   * dispatch order; {@link #symbolTable()} publishes this exact list.
   */
  private static final String[] TABLE = {
    "exp:f64:1", "expf:f32:1",
    "expm1:f64:1", "expm1f:f32:1",
    "log:f64:1", "logf:f32:1",
    "log1p:f64:1", "log1pf:f32:1",
    "pow:f64:2", "powf:f32:2",
    "sin:f64:1", "sinf:f32:1",
    "cos:f64:1", "cosf:f32:1",
    "tan:f64:1", "tanf:f32:1",
    "asin:f64:1", "asinf:f32:1",
    "acos:f64:1", "acosf:f32:1",
    "atan:f64:1", "atanf:f32:1",
    "sinh:f64:1", "sinhf:f32:1",
    "cosh:f64:1", "coshf:f32:1",
    "tanh:f64:1", "tanhf:f32:1",
    "asinh:f64:1", "asinhf:f32:1",
    "acosh:f64:1", "acoshf:f32:1",
    "atanh:f64:1", "atanhf:f32:1",
  };

  /** Dispatch indices into {@link #TABLE}, in frozen order. */
  private static final int EXP = 0;
  private static final int EXPF = 1;
  private static final int EXPM1 = 2;
  private static final int EXPM1F = 3;
  private static final int LOG = 4;
  private static final int LOGF = 5;
  private static final int LOG1P = 6;
  private static final int LOG1PF = 7;
  private static final int POW = 8;
  private static final int POWF = 9;
  private static final int SIN = 10;
  private static final int SINF = 11;
  private static final int COS = 12;
  private static final int COSF = 13;
  private static final int TAN = 14;
  private static final int TANF = 15;
  private static final int ASIN = 16;
  private static final int ASINF = 17;
  private static final int ACOS = 18;
  private static final int ACOSF = 19;
  private static final int ATAN = 20;
  private static final int ATANF = 21;
  private static final int SINH = 22;
  private static final int SINHF = 23;
  private static final int COSH = 24;
  private static final int COSHF = 25;
  private static final int TANH = 26;
  private static final int TANHF = 27;
  private static final int ASINH = 28;
  private static final int ASINHF = 29;
  private static final int ACOSH = 30;
  private static final int ACOSHF = 31;
  private static final int ATANH = 32;
  private static final int ATANHF = 33;

  /** Published frozen table view. */
  private static final List<String> TABLE_VIEW = List.of(TABLE);

  /** Symbol names in dispatch order, parsed from {@link #TABLE}. */
  private static final String[] NAMES = new String[TABLE.length];

  /** Downcall descriptors in dispatch order, parsed from {@link #TABLE}. */
  private static final FunctionDescriptor[] DESCRIPTORS =
      new FunctionDescriptor[TABLE.length];

  /** Frozen symbol name to dispatch index. */
  private static final Map<String, Integer> INDEX = new HashMap<>();

  static {
    if (TABLE.length != 34) {
      throw new AssertionError("NativeMath frozen table must hold 34 rows");
    }
    for (int i = 0; i < TABLE.length; i++) {
      String[] parts = TABLE[i].split(":", -1);
      if (parts.length != 3) {
        throw new AssertionError("NativeMath bad frozen row: " + TABLE[i]);
      }
      String name = parts[0];
      String carrier = parts[1];
      int arity;
      try {
        arity = Integer.parseInt(parts[2]);
      } catch (NumberFormatException e) {
        throw new AssertionError("NativeMath bad arity: " + TABLE[i], e);
      }
      boolean f64;
      if ("f64".equals(carrier)) {
        f64 = true;
      } else if ("f32".equals(carrier)) {
        f64 = false;
      } else {
        throw new AssertionError("NativeMath bad carrier: " + TABLE[i]);
      }
      if (arity != 1 && arity != 2) {
        throw new AssertionError("NativeMath bad arity: " + TABLE[i]);
      }
      if (INDEX.put(name, i) != null) {
        throw new AssertionError("NativeMath duplicate symbol: " + name);
      }
      NAMES[i] = name;
      DESCRIPTORS[i] = describe(f64, arity, TABLE[i]);
    }
    if (INDEX.size() != 34) {
      throw new AssertionError("NativeMath frozen index must hold 34 symbols");
    }
  }

  private static FunctionDescriptor describe(boolean f64, int arity, String row) {
    if (f64 && arity == 1) {
      return FunctionDescriptor.of(
          ValueLayout.JAVA_DOUBLE, ValueLayout.JAVA_DOUBLE);
    }
    if (!f64 && arity == 1) {
      return FunctionDescriptor.of(
          ValueLayout.JAVA_FLOAT, ValueLayout.JAVA_FLOAT);
    }
    if (f64 && arity == 2) {
      return FunctionDescriptor.of(ValueLayout.JAVA_DOUBLE,
          ValueLayout.JAVA_DOUBLE, ValueLayout.JAVA_DOUBLE);
    }
    if (!f64 && arity == 2) {
      return FunctionDescriptor.of(ValueLayout.JAVA_FLOAT,
          ValueLayout.JAVA_FLOAT, ValueLayout.JAVA_FLOAT);
    }
    throw new AssertionError("NativeMath undescribable row: " + row);
  }

  /**
   * Wave 33H lazy native binding: resolved symbol addresses; the
   * expensive {@code downcallHandle} adapters link on first use (see
   * {@link #handle}/{@link #linkHandle}). Startup selection ({@link
   * #bind}) still resolves all 34 symbols eagerly, fail-closed.
   */
  private static final class Binding {
    final MemorySegment[] addresses;
    volatile MethodHandle[] handles;
    final Object handleLock = new Object();
    /** True once every linked handle used {@code critical(false)}. */
    volatile boolean allCritical = true;
    /** Number of handles linked so far (for the mode observation). */
    volatile int linkedCount;

    Binding(MemorySegment[] addresses) {
      this.addresses = addresses;
      this.handles = new MethodHandle[TABLE.length];
    }
  }

  private static final Object SELECT_LOCK = new Object();

  /** Null until {@link #selectNativeProfile()} succeeds; never cleared. */
  private static volatile Binding nativeBinding;

  /**
   * W19-1: how the bound downcalls were linked: {@code "critical(false)"}
   * when the {@code critical(false)} link succeeded, {@code "standard"}
   * when it fell back to a plain downcall, {@code null} until
   * {@link #selectNativeProfile()} succeeds. Never cleared. Private
   * observability for the Wave 19 check (read reflectively; the public
   * surface stays the 34 operand lanes, per the confinement rule above).
   */
  private static volatile String boundDowncallMode;

  /**
   * The frozen 34 binding rows ({@code symbol:carrier:arity}) as an
   * unmodifiable list. Pure metadata: available in every profile without
   * binding anything. Package-private: trusted in-package callers only.
   */
  static List<String> symbolTable() {
    return TABLE_VIEW;
  }

  /**
   * True once {@link #selectNativeProfile()} has succeeded. Never unsets.
   * Package-private: trusted in-package callers only.
   */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  /**
   * Fail-closed native-access gate. Requires JVM native access for this
   * module and throws {@code IllegalStateException} with a {@code REFUSED}
   * prefix without the grant — never warning-only, never a partial bind.
   * Package-private: trusted in-package callers only.
   */
  static void requireNativeAccess() {
    if (!NativeMath.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: NativeMath requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libm"
              + " without the grant");
    }
  }

  /**
   * One-way, idempotent native-profile selection. First passes the
   * fail-closed native-access gate (refuses loudly without the grant,
   * before any library load); then resolves all 34 symbols from
   * {@link #LIBRARY_PATH} with their frozen descriptors, or throws
   * {@code IllegalStateException} leaving the pure profile (and its
   * refusal behavior) in force. A second call after success is a no-op.
   * Package-private: trusted in-package callers only.
   */
  static void selectNativeProfile() {
    if (nativeBinding != null) {
      return;
    }
    synchronized (SELECT_LOCK) {
      if (nativeBinding != null) {
        return;
      }
      requireNativeAccess();
      nativeBinding = bind();
    }
  }

  /**
   * Native address of one frozen symbol. Requires the native profile
   * (pure profile refuses); unknown names are rejected. Read-only
   * observation for binding provenance records. Package-private:
   * trusted in-package callers only.
   */
  static long symbolAddress(String symbol) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: NativeMath symbolAddress requires the native profile;"
              + " pure profile has no libm binding");
    }
    Integer index = INDEX.get(symbol);
    if (index == null) {
      throw new IllegalArgumentException(
          "NativeMath unknown symbol '" + symbol + "'; not one of the frozen 34");
    }
    return binding.addresses[index].address();
  }

  // The restricted call below (explicit library load) is part of the
  // native surface of this seam; the downcall link moved to linkHandle
  // (lazy, on first use). Suppression is scoped to these methods only,
  // and the JVM still requires --enable-native-access at run time.
  //
  // <p>Startup contract: all 34 symbols must resolve here, eagerly, or
  // selection throws leaving the pure profile in force (fail-closed
  // exit 5 upstream). Only the downcallHandle adapter construction is
  // deferred; the per-handle critical/standard mode still resolves
  // exactly as before, on first use.
  @SuppressWarnings("restricted")
  private static Binding bind() {
    SymbolLookup lookup;
    try {
      lookup = SymbolLookup.libraryLookup(LIBRARY_PATH, Arena.global());
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: NativeMath native-profile selection denied: JVM native"
              + " access is not enabled for this module: " + e,
          e);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "NativeMath native-profile selection failed: cannot load "
              + LIBRARY_PATH + ": " + e,
          e);
    }
    MemorySegment[] addresses = new MemorySegment[TABLE.length];
    for (int i = 0; i < TABLE.length; i++) {
      String name = NAMES[i];
      MemorySegment symbol = lookup.find(name).orElseThrow(
          () -> new IllegalStateException(
              "NativeMath native-profile selection failed: missing symbol "
                  + name + " in " + LIBRARY_PATH));
      addresses[i] = symbol;
    }
    return new Binding(addresses);
  }

  /** One link attempt: the handle plus whether {@code critical(false)} applied. */
  private record LinkResult(MethodHandle handle, boolean critical) {}

  /**
   * W19-1: link one scalar leaf with {@code critical(false)}, falling back
   * to a plain downcall when the runtime rejects the option
   * ({@code UnsupportedOperationException}/{@code IllegalArgumentException}).
   * A restricted-call denial ({@code IllegalCallerException}) is never
   * swallowed: it propagates to the REFUSED gate above. The fallback keeps
   * exact call semantics; only the safepoint discipline differs.
   */
  // Restricted downcall link with options; same suppression idiom as
  // FdWaitOps/IconvOps (the option-bearing overload is the restricted one).
  @SuppressWarnings("restricted")
  private static LinkResult linkCritical(
      Linker linker, MemorySegment symbol, FunctionDescriptor descriptor) {
    try {
      return new LinkResult(
          linker.downcallHandle(symbol, descriptor, Linker.Option.critical(false)), true);
    } catch (UnsupportedOperationException | IllegalArgumentException e) {
      return new LinkResult(linker.downcallHandle(symbol, descriptor), false);
    }
  }

  /**
   * Lazily links (and memoizes) one downcall handle, preserving the
   * W19-1 critical/standard discipline exactly; thread-safe per handle.
   * The mode observation ({@link #boundDowncallMode}) resolves once
   * every handle has linked, exactly as the eager selection recorded.
   */
  private static MethodHandle linkHandle(Binding binding, int index, String name) {
    LinkResult linked;
    try {
      linked = linkCritical(
          Linker.nativeLinker(), binding.addresses[index], DESCRIPTORS[index]);
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: NativeMath native-profile selection denied while linking "
              + name + ": " + e,
          e);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "NativeMath native-profile selection failed: cannot link "
              + name + TABLE_VIEW.get(index).substring(name.length()) + ": " + e,
          e);
    }
    synchronized (binding.handleLock) {
      if (!linked.critical()) {
        binding.allCritical = false;
      }
      binding.linkedCount++;
      if (binding.linkedCount == TABLE.length) {
        boundDowncallMode = binding.allCritical ? "critical(false)" : "standard";
      }
    }
    return linked.handle();
  }

  private static MethodHandle handle(int index, String facade) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: NativeMath " + facade + " requires the native profile;"
              + " pure profile has no libm binding");
    }
    MethodHandle h = binding.handles[index];
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.handles[index];
      if (h == null) {
        h = linkHandle(binding, index, NAMES[index]);
        MethodHandle[] next = binding.handles.clone();
        next[index] = h;
        binding.handles = next;
      }
      return h;
    }
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "NativeMath downcall failed: " + symbol + ": " + cause, cause);
  }

  /** {@code double exp(double)}: raw bits in, raw bits out. */
  public static long expDouble(long bits) {
    MethodHandle h = handle(EXP, "expDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("exp", t);
    }
  }

  /** {@code float expf(float)}: low32 bits in, zero-extended low32 out. */
  public static long expFloat(long bits) {
    MethodHandle h = handle(EXPF, "expFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("expf", t);
    }
  }

  /** {@code double expm1(double)}: raw bits in, raw bits out. */
  public static long expm1Double(long bits) {
    MethodHandle h = handle(EXPM1, "expm1Double");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("expm1", t);
    }
  }

  /** {@code float expm1f(float)}: low32 bits in, zero-extended low32 out. */
  public static long expm1Float(long bits) {
    MethodHandle h = handle(EXPM1F, "expm1Float");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("expm1f", t);
    }
  }

  /** {@code double log(double)}: raw bits in, raw bits out. */
  public static long logDouble(long bits) {
    MethodHandle h = handle(LOG, "logDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("log", t);
    }
  }

  /** {@code float logf(float)}: low32 bits in, zero-extended low32 out. */
  public static long logFloat(long bits) {
    MethodHandle h = handle(LOGF, "logFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("logf", t);
    }
  }

  /** {@code double log1p(double)}: raw bits in, raw bits out. */
  public static long log1pDouble(long bits) {
    MethodHandle h = handle(LOG1P, "log1pDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("log1p", t);
    }
  }

  /** {@code float log1pf(float)}: low32 bits in, zero-extended low32 out. */
  public static long log1pFloat(long bits) {
    MethodHandle h = handle(LOG1PF, "log1pFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("log1pf", t);
    }
  }

  /** {@code double pow(double, double)}: raw bits in, raw bits out. */
  public static long powerDouble(long xBits, long yBits) {
    MethodHandle h = handle(POW, "powerDouble");
    try {
      double r = (double) h.invokeExact(
          Double.longBitsToDouble(xBits), Double.longBitsToDouble(yBits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("pow", t);
    }
  }

  /** {@code float powf(float, float)}: low32 lanes, zero-extended out. */
  public static long powerFloat(long xBits, long yBits) {
    MethodHandle h = handle(POWF, "powerFloat");
    try {
      float r = (float) h.invokeExact(
          Float.intBitsToFloat((int) xBits), Float.intBitsToFloat((int) yBits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("powf", t);
    }
  }

  /** {@code double sin(double)}: raw bits in, raw bits out. */
  public static long sinDouble(long bits) {
    MethodHandle h = handle(SIN, "sinDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("sin", t);
    }
  }

  /** {@code float sinf(float)}: low32 bits in, zero-extended low32 out. */
  public static long sinFloat(long bits) {
    MethodHandle h = handle(SINF, "sinFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("sinf", t);
    }
  }

  /** {@code double cos(double)}: raw bits in, raw bits out. */
  public static long cosDouble(long bits) {
    MethodHandle h = handle(COS, "cosDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("cos", t);
    }
  }

  /** {@code float cosf(float)}: low32 bits in, zero-extended low32 out. */
  public static long cosFloat(long bits) {
    MethodHandle h = handle(COSF, "cosFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("cosf", t);
    }
  }

  /** {@code double tan(double)}: raw bits in, raw bits out. */
  public static long tanDouble(long bits) {
    MethodHandle h = handle(TAN, "tanDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("tan", t);
    }
  }

  /** {@code float tanf(float)}: low32 bits in, zero-extended low32 out. */
  public static long tanFloat(long bits) {
    MethodHandle h = handle(TANF, "tanFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("tanf", t);
    }
  }

  /** {@code double asin(double)}: raw bits in, raw bits out. */
  public static long asinDouble(long bits) {
    MethodHandle h = handle(ASIN, "asinDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("asin", t);
    }
  }

  /** {@code float asinf(float)}: low32 bits in, zero-extended low32 out. */
  public static long asinFloat(long bits) {
    MethodHandle h = handle(ASINF, "asinFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("asinf", t);
    }
  }

  /** {@code double acos(double)}: raw bits in, raw bits out. */
  public static long acosDouble(long bits) {
    MethodHandle h = handle(ACOS, "acosDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("acos", t);
    }
  }

  /** {@code float acosf(float)}: low32 bits in, zero-extended low32 out. */
  public static long acosFloat(long bits) {
    MethodHandle h = handle(ACOSF, "acosFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("acosf", t);
    }
  }

  /** {@code double atan(double)}: raw bits in, raw bits out. */
  public static long atanDouble(long bits) {
    MethodHandle h = handle(ATAN, "atanDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("atan", t);
    }
  }

  /** {@code float atanf(float)}: low32 bits in, zero-extended low32 out. */
  public static long atanFloat(long bits) {
    MethodHandle h = handle(ATANF, "atanFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("atanf", t);
    }
  }

  /** {@code double sinh(double)}: raw bits in, raw bits out. */
  public static long sinhDouble(long bits) {
    MethodHandle h = handle(SINH, "sinhDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("sinh", t);
    }
  }

  /** {@code float sinhf(float)}: low32 bits in, zero-extended low32 out. */
  public static long sinhFloat(long bits) {
    MethodHandle h = handle(SINHF, "sinhFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("sinhf", t);
    }
  }

  /** {@code double cosh(double)}: raw bits in, raw bits out. */
  public static long coshDouble(long bits) {
    MethodHandle h = handle(COSH, "coshDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("cosh", t);
    }
  }

  /** {@code float coshf(float)}: low32 bits in, zero-extended low32 out. */
  public static long coshFloat(long bits) {
    MethodHandle h = handle(COSHF, "coshFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("coshf", t);
    }
  }

  /** {@code double tanh(double)}: raw bits in, raw bits out. */
  public static long tanhDouble(long bits) {
    MethodHandle h = handle(TANH, "tanhDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("tanh", t);
    }
  }

  /** {@code float tanhf(float)}: low32 bits in, zero-extended low32 out. */
  public static long tanhFloat(long bits) {
    MethodHandle h = handle(TANHF, "tanhFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("tanhf", t);
    }
  }

  /** {@code double asinh(double)}: raw bits in, raw bits out. */
  public static long asinhDouble(long bits) {
    MethodHandle h = handle(ASINH, "asinhDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("asinh", t);
    }
  }

  /** {@code float asinhf(float)}: low32 bits in, zero-extended low32 out. */
  public static long asinhFloat(long bits) {
    MethodHandle h = handle(ASINHF, "asinhFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("asinhf", t);
    }
  }

  /** {@code double acosh(double)}: raw bits in, raw bits out. */
  public static long acoshDouble(long bits) {
    MethodHandle h = handle(ACOSH, "acoshDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("acosh", t);
    }
  }

  /** {@code float acoshf(float)}: low32 bits in, zero-extended low32 out. */
  public static long acoshFloat(long bits) {
    MethodHandle h = handle(ACOSHF, "acoshFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("acoshf", t);
    }
  }

  /** {@code double atanh(double)}: raw bits in, raw bits out. */
  public static long atanhDouble(long bits) {
    MethodHandle h = handle(ATANH, "atanhDouble");
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed("atanh", t);
    }
  }

  /** {@code float atanhf(float)}: low32 bits in, zero-extended low32 out. */
  public static long atanhFloat(long bits) {
    MethodHandle h = handle(ATANHF, "atanhFloat");
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed("atanhf", t);
    }
  }
}
