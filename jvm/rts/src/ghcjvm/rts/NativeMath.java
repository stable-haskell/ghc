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
 * atanh, atanhf}. One further leg, {@code tgamma} (double only),
 * lives deliberately outside this frozen 34-row table: it binds
 * lazily, on first use, from the one already-bound provider (see
 * {@link #tgammaDouble}); it is not in {@link #symbolTable()} and
 * {@link #symbolAddress} still refuses it as unknown.
 * Unary descriptors are {@code (f64)->f64} /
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
 * the one-way transition: it binds one explicit provider from
 * {@link PosixLibcLookup#libmCandidates} (Darwin libSystem; Linux frozen
 * {@code libm.so.6} then {@code libc.so.6} rows — see Note [W294 OS-Aware
 * Libc Libm Lookup] in {@code PosixLibcLookup}) and resolves all 34
 * symbols, or fails closed leaving the pure profile in force. Selection
 * is idempotent; there is no deselect.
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
 * as the Darwin libSystem entry. No {@code defaultLookup}, no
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
 * <p>Runtime requirements: the host must provide one provider from
 * {@link PosixLibcLookup#libmCandidates} (Darwin libSystem; Linux
 * {@code libm.so.6}/{@code libc.so.6}), and the JVM must grant native access to the unnamed
 * module ({@code --enable-native-access=ALL-UNNAMED}). Without the grant,
 * selection refuses via the gate instead of binding. Observed bits are
 * valid only for the recorded host OS/library identity; nothing here pins
 * cross-host or post-upgrade exactness.
 */
public final class NativeMath {
  private NativeMath() {}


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
      parseRow(i);
    }
    if (INDEX.size() != 34) {
      throw new AssertionError("NativeMath frozen index must hold 34 symbols");
    }
  }

  /**
   * Parse one frozen binding row ({@code symbol:carrier:arity}) without
   * regex: the historical {@code split} compiled a {@code Pattern} per
   * row at class init; the explicit colon scan decides the identical
   * language with no regex traffic and byte-identical refusals.
   */
  private static void parseRow(int i) {
    String row = TABLE[i];
    int first = row.indexOf(':');
    int second = first < 0 ? -1 : row.indexOf(':', first + 1);
    if (first < 0 || second < 0 || row.indexOf(':', second + 1) >= 0) {
      throw new AssertionError("NativeMath bad frozen row: " + row);
    }
    String name = row.substring(0, first);
    String carrier = row.substring(first + 1, second);
    int arity;
    try {
      arity = Integer.parseInt(row.substring(second + 1));
    } catch (NumberFormatException e) {
      throw new AssertionError("NativeMath bad arity: " + row, e);
    }
    boolean f64;
    if ("f64".equals(carrier)) {
      f64 = true;
    } else if ("f32".equals(carrier)) {
      f64 = false;
    } else {
      throw new AssertionError("NativeMath bad carrier: " + row);
    }
    if (arity != 1 && arity != 2) {
      throw new AssertionError("NativeMath bad arity: " + row);
    }
    if (INDEX.put(name, i) != null) {
      throw new AssertionError("NativeMath duplicate symbol: " + name);
    }
    NAMES[i] = name;
    DESCRIPTORS[i] = describe(f64, arity, row);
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
    /** Winning provider path (provenance for binding records). */
    final String libraryPath;
    // Keep optional C calls tied to the exact selected provider.
    final SymbolLookup lookup;
    volatile MethodHandle tgamma;
    volatile MethodHandle[] handles;
    final Object handleLock = new Object();
    /** True once every linked handle used {@code critical(false)}. */
    volatile boolean allCritical = true;
    /** Number of handles linked so far (for the mode observation). */
    volatile int linkedCount;

    Binding(MemorySegment[] addresses, String libraryPath, SymbolLookup lookup) {
      this.lookup = lookup;
      this.addresses = addresses;
      this.libraryPath = libraryPath;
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
   * Winning provider path recorded by the successful bind, or {@code null}
   * in the pure profile. Package-private diagnostic: trusted in-package
   * callers only; never a public field.
   */
  static String boundLibraryPath() {
    Binding binding = nativeBinding;
    return binding == null ? null : binding.libraryPath;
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
   * before any library load); then resolves all 34 symbols from the
   * first {@link PosixLibcLookup#libmCandidates} provider that has them
   * all, with their frozen descriptors, or throws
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
      throw coldUnknownSymbol(symbol);
    }
    return binding.addresses[index].address();
  }

  /** Cold unknown-symbol refusal: message byte-identical, built off the path. */
  private static IllegalArgumentException coldUnknownSymbol(String symbol) {
    return new IllegalArgumentException(
        "NativeMath unknown symbol '" + symbol + "'; not one of the frozen 34");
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
    List<String> candidates = PosixLibcLookup.libmCandidates();
    RuntimeException last = null;
    String missing = "";
    for (String candidate : candidates) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (IllegalCallerException e) {
        throw new IllegalStateException(
            "REFUSED: NativeMath native-profile selection denied: JVM native"
                + " access is not enabled for this module: " + e,
            e);
      } catch (RuntimeException e) {
        last = e;
        continue;
      }
      MemorySegment[] addresses = new MemorySegment[TABLE.length];
      boolean complete = true;
      for (int i = 0; i < TABLE.length; i++) {
        java.util.Optional<MemorySegment> found = lookup.find(NAMES[i]);
        if (found.isEmpty()) {
          missing += " [" + candidate + ": missing symbol " + NAMES[i] + "]";
          complete = false;
          break;
        }
        addresses[i] = found.get();
      }
      if (complete) {
        return new Binding(addresses, candidate, lookup);
      }
    }
    throw coldBindFailed(candidates, missing, last);
  }

  /** Cold bind-failure refusal: every tried provider, built off the path. */
  private static IllegalStateException coldBindFailed(
      List<String> candidates, String missing, RuntimeException last) {
    return new IllegalStateException(
        "NativeMath native-profile selection failed: no OS-aware libm"
            + " candidate provided all 34 symbols: " + candidates + missing
            + (last == null ? "" : ": " + last),
        last);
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
      throw coldLinkDenied(name, e);
    } catch (RuntimeException e) {
      throw coldLinkFailed(index, name, e);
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

  /** Cold link-denial refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldLinkDenied(String name, IllegalCallerException e) {
    return new IllegalStateException(
        "REFUSED: NativeMath native-profile selection denied while linking "
            + name + ": " + e,
        e);
  }

  /** Cold link-failure refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldLinkFailed(int index, String name, RuntimeException e) {
    return new IllegalStateException(
        "NativeMath native-profile selection failed: cannot link "
            + name + TABLE_VIEW.get(index).substring(name.length()) + ": " + e,
        e);
  }

  /** Cold pure-profile refusal: message byte-identical, built off the call path. */
  private static IllegalStateException coldPureProfile(String facade) {
    return new IllegalStateException(
        "REFUSED: NativeMath " + facade + " requires the native profile;"
            + " pure profile has no libm binding");
  }

  private static MethodHandle handle(int index, String facade) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw coldPureProfile(facade);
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

  /**
   * The optional C function is outside the frozen primop table. Resolve
   * it on demand through the same lookup, without a second library open
   * or a dependency on tgamma for programs using only the primops.
   * The table's downcall mode counts only its own entries.
   */
  private static MethodHandle tgammaLane() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw coldPureProfile("tgammaDouble");
    }
    MethodHandle h = binding.tgamma;
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.tgamma;
      if (h != null) {
        return h;
      }
      java.util.Optional<MemorySegment> found = binding.lookup.find("tgamma");
      if (found.isEmpty()) {
        throw coldTgammaMissing(binding.libraryPath);
      }
      LinkResult linked;
      try {
        linked = linkCritical(
            Linker.nativeLinker(),
            found.get(),
            FunctionDescriptor.of(ValueLayout.JAVA_DOUBLE, ValueLayout.JAVA_DOUBLE));
      } catch (IllegalCallerException e) {
        throw coldLinkDenied("tgamma", e);
      } catch (RuntimeException e) {
        throw coldTgammaLinkFailed(e);
      }
      binding.tgamma = linked.handle();
      return linked.handle();
    }
  }

  /** Cold missing-symbol refusal for the {@code tgamma} lane. */
  private static IllegalStateException coldTgammaMissing(String library) {
    return new IllegalStateException(
        "REFUSED: NativeMath tgammaDouble requires libm tgamma from the bound"
            + " provider; " + library + " does not provide it");
  }

  /** Cold link-failure refusal for the {@code tgamma} lane. */
  private static IllegalStateException coldTgammaLinkFailed(RuntimeException e) {
    return new IllegalStateException(
        "NativeMath tgammaDouble failed to link tgamma:f64:1: " + e, e);
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "NativeMath downcall failed: " + symbol + ": " + cause, cause);
  }

  /**
   * B3 shape (perf-math-float-b3): one shared unary-double lane body, so
   * each double facade is a single tail call (well under
   * {@code -XX:FreqInlineSize=325}) instead of its own try/catch plus
   * conversion copy. Bit transport is unchanged: raw bits in, raw bits
   * out, and every failure still routes through {@link #failed} with the
   * facade's own symbol. The {@code invokeExact} call site here carries
   * the exact {@code (double)double} type of every bound unary-double
   * handle, so linkage is identical to the former per-facade call sites.
   */
  private static long callDouble(MethodHandle h, long bits, String symbol) {
    try {
      double r = (double) h.invokeExact(Double.longBitsToDouble(bits));
      return Double.doubleToRawLongBits(r);
    } catch (Throwable t) {
      throw failed(symbol, t);
    }
  }

  /**
   * B3 shape (perf-math-float-b3): one shared unary-float lane body, with
   * the same contract as {@link #callDouble} for the low-32 lanes
   * (zero-extended out). The {@code invokeExact} call site carries the
   * exact {@code (float)float} type of every bound unary-float handle.
   */
  private static long callFloat(MethodHandle h, long bits, String symbol) {
    try {
      float r = (float) h.invokeExact(Float.intBitsToFloat((int) bits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed(symbol, t);
    }
  }

  /**
   * B3 shape (perf-math-float-b3): one shared binary lane body for the
   * two {@code pow}/{@code powf} facades. The {@code invokeExact} call
   * site carries the exact {@code (double,double)double} or
   * {@code (float,float)float} type of the bound handle, selected by
   * {@code wide}.
   */
  private static long callPow(MethodHandle h, long xBits, long yBits, String symbol, boolean wide) {
    try {
      if (wide) {
        double r = (double) h.invokeExact(
            Double.longBitsToDouble(xBits), Double.longBitsToDouble(yBits));
        return Double.doubleToRawLongBits(r);
      }
      float r = (float) h.invokeExact(
          Float.intBitsToFloat((int) xBits), Float.intBitsToFloat((int) yBits));
      return ((long) Float.floatToRawIntBits(r)) & 0xFFFFFFFFL;
    } catch (Throwable t) {
      throw failed(symbol, t);
    }
  }

  /** {@code double exp(double)}: raw bits in, raw bits out. */
  public static long expDouble(long bits) {
    return callDouble(handle(EXP, "expDouble"), bits, "exp");
  }

  /** {@code float expf(float)}: low32 bits in, zero-extended low32 out. */
  public static long expFloat(long bits) {
    return callFloat(handle(EXPF, "expFloat"), bits, "expf");
  }

  /** {@code double expm1(double)}: raw bits in, raw bits out. */
  public static long expm1Double(long bits) {
    return callDouble(handle(EXPM1, "expm1Double"), bits, "expm1");
  }

  /** {@code float expm1f(float)}: low32 bits in, zero-extended low32 out. */
  public static long expm1Float(long bits) {
    return callFloat(handle(EXPM1F, "expm1Float"), bits, "expm1f");
  }

  /** {@code double log(double)}: raw bits in, raw bits out. */
  public static long logDouble(long bits) {
    return callDouble(handle(LOG, "logDouble"), bits, "log");
  }

  /** {@code float logf(float)}: low32 bits in, zero-extended low32 out. */
  public static long logFloat(long bits) {
    return callFloat(handle(LOGF, "logFloat"), bits, "logf");
  }

  /** {@code double log1p(double)}: raw bits in, raw bits out. */
  public static long log1pDouble(long bits) {
    return callDouble(handle(LOG1P, "log1pDouble"), bits, "log1p");
  }

  /** {@code float log1pf(float)}: low32 bits in, zero-extended low32 out. */
  public static long log1pFloat(long bits) {
    return callFloat(handle(LOG1PF, "log1pFloat"), bits, "log1pf");
  }

  /** {@code double pow(double, double)}: raw bits in, raw bits out. */
  public static long powerDouble(long xBits, long yBits) {
    return callPow(handle(POW, "powerDouble"), xBits, yBits, "pow", true);
  }

  /** {@code float powf(float, float)}: low32 lanes, zero-extended out. */
  public static long powerFloat(long xBits, long yBits) {
    return callPow(handle(POWF, "powerFloat"), xBits, yBits, "powf", false);
  }

  /** {@code double sin(double)}: raw bits in, raw bits out. */
  public static long sinDouble(long bits) {
    return callDouble(handle(SIN, "sinDouble"), bits, "sin");
  }

  /** {@code float sinf(float)}: low32 bits in, zero-extended low32 out. */
  public static long sinFloat(long bits) {
    return callFloat(handle(SINF, "sinFloat"), bits, "sinf");
  }

  /** {@code double cos(double)}: raw bits in, raw bits out. */
  public static long cosDouble(long bits) {
    return callDouble(handle(COS, "cosDouble"), bits, "cos");
  }

  /** {@code float cosf(float)}: low32 bits in, zero-extended low32 out. */
  public static long cosFloat(long bits) {
    return callFloat(handle(COSF, "cosFloat"), bits, "cosf");
  }

  /** {@code double tan(double)}: raw bits in, raw bits out. */
  public static long tanDouble(long bits) {
    return callDouble(handle(TAN, "tanDouble"), bits, "tan");
  }

  /** {@code float tanf(float)}: low32 bits in, zero-extended low32 out. */
  public static long tanFloat(long bits) {
    return callFloat(handle(TANF, "tanFloat"), bits, "tanf");
  }

  /** {@code double asin(double)}: raw bits in, raw bits out. */
  public static long asinDouble(long bits) {
    return callDouble(handle(ASIN, "asinDouble"), bits, "asin");
  }

  /** {@code float asinf(float)}: low32 bits in, zero-extended low32 out. */
  public static long asinFloat(long bits) {
    return callFloat(handle(ASINF, "asinFloat"), bits, "asinf");
  }

  /** {@code double acos(double)}: raw bits in, raw bits out. */
  public static long acosDouble(long bits) {
    return callDouble(handle(ACOS, "acosDouble"), bits, "acos");
  }

  /** {@code float acosf(float)}: low32 bits in, zero-extended low32 out. */
  public static long acosFloat(long bits) {
    return callFloat(handle(ACOSF, "acosFloat"), bits, "acosf");
  }

  /** {@code double atan(double)}: raw bits in, raw bits out. */
  public static long atanDouble(long bits) {
    return callDouble(handle(ATAN, "atanDouble"), bits, "atan");
  }

  /** {@code float atanf(float)}: low32 bits in, zero-extended low32 out. */
  public static long atanFloat(long bits) {
    return callFloat(handle(ATANF, "atanFloat"), bits, "atanf");
  }

  /** {@code double sinh(double)}: raw bits in, raw bits out. */
  public static long sinhDouble(long bits) {
    return callDouble(handle(SINH, "sinhDouble"), bits, "sinh");
  }

  /** {@code float sinhf(float)}: low32 bits in, zero-extended low32 out. */
  public static long sinhFloat(long bits) {
    return callFloat(handle(SINHF, "sinhFloat"), bits, "sinhf");
  }

  /** {@code double cosh(double)}: raw bits in, raw bits out. */
  public static long coshDouble(long bits) {
    return callDouble(handle(COSH, "coshDouble"), bits, "cosh");
  }

  /** {@code float coshf(float)}: low32 bits in, zero-extended low32 out. */
  public static long coshFloat(long bits) {
    return callFloat(handle(COSHF, "coshFloat"), bits, "coshf");
  }

  /** {@code double tanh(double)}: raw bits in, raw bits out. */
  public static long tanhDouble(long bits) {
    return callDouble(handle(TANH, "tanhDouble"), bits, "tanh");
  }

  /** {@code float tanhf(float)}: low32 bits in, zero-extended low32 out. */
  public static long tanhFloat(long bits) {
    return callFloat(handle(TANHF, "tanhFloat"), bits, "tanhf");
  }

  /** {@code double asinh(double)}: raw bits in, raw bits out. */
  public static long asinhDouble(long bits) {
    return callDouble(handle(ASINH, "asinhDouble"), bits, "asinh");
  }

  /** {@code float asinhf(float)}: low32 bits in, zero-extended low32 out. */
  public static long asinhFloat(long bits) {
    return callFloat(handle(ASINHF, "asinhFloat"), bits, "asinhf");
  }

  /** {@code double acosh(double)}: raw bits in, raw bits out. */
  public static long acoshDouble(long bits) {
    return callDouble(handle(ACOSH, "acoshDouble"), bits, "acosh");
  }

  /** {@code float acoshf(float)}: low32 bits in, zero-extended low32 out. */
  public static long acoshFloat(long bits) {
    return callFloat(handle(ACOSHF, "acoshFloat"), bits, "acoshf");
  }

  /** {@code double atanh(double)}: raw bits in, raw bits out. */
  public static long atanhDouble(long bits) {
    return callDouble(handle(ATANH, "atanhDouble"), bits, "atanh");
  }

  /** {@code float atanhf(float)}: low32 bits in, zero-extended low32 out. */
  public static long atanhFloat(long bits) {
    return callFloat(handle(ATANHF, "atanhFloat"), bits, "atanhf");
  }

  /**
   * {@code double tgamma(double)}: raw bits in, raw bits out; the real
   * bound-provider libm call (no approximation, no {@code Math} fallback).
   * Outside the frozen 34-row table (see {@link #tgammaLane}).
   */
  public static long tgammaDouble(long bits) {
    return callDouble(tgammaLane(), bits, "tgamma");
  }
}
