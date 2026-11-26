// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;

/**
 * Lane 5E zero-overhead {@code ccall unsafe} downcall fast path (Track #7
 * {@code jvm-performance}, INV-FFI-001/002, INV-QUAL-007).
 *
 * <p>Pre-bound, capture-free JDK 25 FFM {@code Linker.Option.critical(false)}
 * downcalls for the non-blocking {@code ccall unsafe} scalar leaves every
 * hot FFI loop actually calls ({@code abs}, {@code labs}, {@code llabs},
 * {@code fabs}). Each handle is a {@code static final} constant resolved once
 * at class init from the unshadowed system {@code defaultLookup()}: a call
 * site (or a {@code CONSTANT_Dynamic} bootstrap such as {@link
 * FfiDowncallBootstrap}) constant-folds the target, so HotSpot C2 inlines the
 * downcall into machine registers with no per-call lookup, no carrier state,
 * and no errno publish/capture.
 *
 * <p>Note [Unsafe FFI fast path]: the fast path is reachable only through
 * {@link #isUnsafeFastEligible}, which fails closed:
 *
 * <ul>
 *   <li>INV-FFI-002 safety classification: only {@code "unsafe"} is eligible;
 *       {@code "safe"} and {@code "interruptible"} stay on the {@link
 *       MallocOps} plan path with identical semantics (a safe call lowered as
 *       unsafe would skip the scheduler coordination its masking contract
 *       requires).</li>
 *   <li>Only static symbols: dynamic function pointers, upcall stubs, raw
 *       addresses ({@code <dynamic>}, {@code <wrapper>}, {@code &}-labels)
 *       and any wrapper label stay on the plan path.</li>
 *   <li>Only the exact allowlisted {@code (symbol, sig)} shapes below: any
 *       other symbol (blocking, allocating, callback-taking, fd-ordering, or
 *       merely unresolvable) and any pointer/float lane outside the four
 *       rows refuses, so lifetimes, bound-thread requirements, and errno
 *       behavior are exactly the plan path's. The eligible lanes are pure
 *       unboxed scalars, so no root registration or lifetime extension is
 *       needed; callers with {@code Addr}/segment arguments keep using
 *       {@code MallocOps}.</li>
 *   <li>Masking is untouched (the leaves never block, so no async-delivery
 *       point exists inside the call) and every caller still runs {@link
 *       MallocOps#checkPostCall} after the downcall, exactly like the
 *       {@code invokedynamic} sites the compiler emits for {@code ccall
 *       unsafe} scalars, so pending {@code throwTo} and
 *       scheduler exit requests deliver immediately post-call.</li>
 * </ul>
 *
 * <p>A {@code null} handle (symbol missing from this host's libc, or the JDK
 * refusing the {@code critical} linkage) latches permanently: the typed entry
 * throws {@code REFUSED} and the caller falls back to the plan path. Nothing
 * here ever synthesizes a result for an unlinked symbol.
 */
@SuppressWarnings("restricted")
public final class UnsafeFfiFastPath {
  private UnsafeFfiFastPath() {}

  /** Exact eligible shapes: {@code (symbol, sig)} pairs with pre-bound handles. */
  private static final String SIG_INT32_TO_INT32 = "int32->int32";
  private static final String SIG_INT64_TO_INT64 = "int64->int64";
  private static final String SIG_DOUBLE_TO_DOUBLE = "double->double";

  private static MethodHandle linkIntToInt(String symbol) {
    try {
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find(symbol);
      if (sym.isEmpty()) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker()
          .downcallHandle(
              sym.get(),
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.JAVA_INT),
              java.lang.foreign.Linker.Option.critical(false));
    } catch (Throwable ignored) {
      return null;
    }
  }

  private static MethodHandle linkLongToLong(String symbol) {
    try {
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find(symbol);
      if (sym.isEmpty()) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker()
          .downcallHandle(
              sym.get(),
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_LONG,
                  java.lang.foreign.ValueLayout.JAVA_LONG),
              java.lang.foreign.Linker.Option.critical(false));
    } catch (Throwable ignored) {
      return null;
    }
  }

  private static MethodHandle linkDoubleToDouble(String symbol) {
    try {
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find(symbol);
      if (sym.isEmpty()) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker()
          .downcallHandle(
              sym.get(),
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_DOUBLE,
                  java.lang.foreign.ValueLayout.JAVA_DOUBLE),
              java.lang.foreign.Linker.Option.critical(false));
    } catch (Throwable ignored) {
      return null;
    }
  }

  /** Pre-bound {@code abs} handle, or {@code null} when unlinkable (fail closed). */
  private static final MethodHandle ABS_HANDLE = linkIntToInt("abs");

  /** Pre-bound {@code labs} handle, or {@code null} when unlinkable (fail closed). */
  private static final MethodHandle LABS_HANDLE = linkLongToLong("labs");

  /** Pre-bound {@code llabs} handle, or {@code null} when unlinkable (fail closed). */
  private static final MethodHandle LLABS_HANDLE = linkLongToLong("llabs");

  /** Pre-bound {@code fabs} handle, or {@code null} when unlinkable (fail closed). */
  private static final MethodHandle FABS_HANDLE = linkDoubleToDouble("fabs");

  private static final java.util.concurrent.atomic.LongAdder FFI_HITS =
      new java.util.concurrent.atomic.LongAdder();

  /**
   * The {@code CONSTANT_Dynamic}-cacheable target for {@code symbol}: the
   * pre-bound {@code critical(false)} handle, or {@code null} when the symbol
   * has no pre-bound row (a condy bootstrap must link the generic plan path
   * instead). Never throws.
   */
  public static MethodHandle preboundHandle(String symbol) {
    if ("abs".equals(symbol)) {
      return ABS_HANDLE;
    }
    if ("labs".equals(symbol)) {
      return LABS_HANDLE;
    }
    if ("llabs".equals(symbol)) {
      return LLABS_HANDLE;
    }
    if ("fabs".equals(symbol)) {
      return FABS_HANDLE;
    }
    return null;
  }

  /**
   * Fail-closed eligibility gate for the pre-bound unsafe fast path (see
   * Note [Unsafe FFI fast path]). Only the four exact {@code (symbol, sig)}
   * rows with a linked handle, reached as {@code ccall unsafe static}
   * non-wrapper calls, are eligible; everything else answers {@code false}
   * so the caller keeps the {@link MallocOps} plan path bit-for-bit. Never
   * throws.
   */
  public static boolean isUnsafeFastEligible(
      String symbol, String sig, String safety, boolean dynamic, boolean wrapper) {
    if (dynamic || wrapper) {
      return false;
    }
    if (!"unsafe".equals(safety)) {
      return false;
    }
    if (symbol == null || sig == null) {
      return false;
    }
    if (!MallocOps.isCriticalLeafSymbol(symbol)) {
      return false;
    }
    return switch (symbol) {
      case "abs" -> SIG_INT32_TO_INT32.equals(sig) && ABS_HANDLE != null;
      case "labs" -> SIG_INT64_TO_INT64.equals(sig) && LABS_HANDLE != null;
      case "llabs" -> SIG_INT64_TO_INT64.equals(sig) && LLABS_HANDLE != null;
      case "fabs" -> SIG_DOUBLE_TO_DOUBLE.equals(sig) && FABS_HANDLE != null;
      default -> false;
    };
  }

  /** Completed pre-bound unsafe fast calls (test observability). */
  public static long fastHits() {
    return FFI_HITS.sum();
  }

  private static IllegalStateException refused(String symbol) {
    return new IllegalStateException("REFUSED: unsafe fast path has no linked handle for " + symbol);
  }

  /**
   * Zero-overhead {@code abs}: exact {@code (int)int critical(false)}
   * downcall, no boxing, no carrier. Throws {@code REFUSED} when unlinked.
   */
  public static int absFast(int x) {
    MethodHandle mh = ABS_HANDLE;
    if (mh == null) {
      throw refused("abs");
    }
    try {
      int r = (int) mh.invokeExact(x);
      FFI_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw new IllegalStateException("FFI unsafe fast abs failed: " + t, t);
    }
  }

  /**
   * Zero-overhead {@code labs}: exact {@code (long)long critical(false)}
   * downcall. Throws {@code REFUSED} when unlinked.
   */
  public static long labsFast(long x) {
    MethodHandle mh = LABS_HANDLE;
    if (mh == null) {
      throw refused("labs");
    }
    try {
      long r = (long) mh.invokeExact(x);
      FFI_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw new IllegalStateException("FFI unsafe fast labs failed: " + t, t);
    }
  }

  /**
   * Zero-overhead {@code llabs}: exact {@code (long)long critical(false)}
   * downcall. Throws {@code REFUSED} when unlinked.
   */
  public static long llabsFast(long x) {
    MethodHandle mh = LLABS_HANDLE;
    if (mh == null) {
      throw refused("llabs");
    }
    try {
      long r = (long) mh.invokeExact(x);
      FFI_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw new IllegalStateException("FFI unsafe fast llabs failed: " + t, t);
    }
  }

  /**
   * Zero-overhead {@code fabs}: exact {@code (double)double critical(false)}
   * downcall. Throws {@code REFUSED} when unlinked.
   */
  public static double fabsFast(double x) {
    MethodHandle mh = FABS_HANDLE;
    if (mh == null) {
      throw refused("fabs");
    }
    try {
      double r = (double) mh.invokeExact(x);
      FFI_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw new IllegalStateException("FFI unsafe fast fabs failed: " + t, t);
    }
  }

  /**
   * The exact pre-bound handle's type for {@code symbol} (condy-shape
   * introspection), or {@code null} when the symbol has no pre-bound row.
   */
  public static MethodType preboundType(String symbol) {
    MethodHandle mh = preboundHandle(symbol);
    return mh == null ? null : mh.type();
  }

  // ---------------------------------------------------------- ForeignPtr fast path

  private static final java.util.concurrent.atomic.LongAdder FPTR_HITS =
      new java.util.concurrent.atomic.LongAdder();
  private static final java.util.concurrent.atomic.LongAdder FPTR_MISSES =
      new java.util.concurrent.atomic.LongAdder();

  /**
   * Fast-path {@code $waddForeignPtrConcFinalizer}: the {@link
   * ForeignPtrOps#addConcFinalizer} single-CAS install with hit/miss
   * accounting. {@link Abi#RETURN} counts a fast hit; {@link
   * ForeignPtrOps#FALLBACK} (or any other status) counts a miss so the caller
   * falls through to the worker body with identical semantics. Registers
   * match the wrapped call exactly.
   */
  public static int addConcFinalizerFast(
      Fiber f,
      Object contentsOrFp,
      Object fin,
      Info fpInfo,
      Info plainInfo,
      Info mallocInfo,
      Info haskInfo,
      Info noFinInfo,
      Info cFinInfo,
      Info consInfo,
      Object nilStatic,
      Object unitStatic,
      Object noFinStatic) {
    int st =
        ForeignPtrOps.addConcFinalizer(
            f,
            contentsOrFp,
            fin,
            fpInfo,
            plainInfo,
            mallocInfo,
            haskInfo,
            noFinInfo,
            cFinInfo,
            consInfo,
            nilStatic,
            unitStatic,
            noFinStatic);
    if (st == Abi.RETURN) {
      FPTR_HITS.increment();
    } else {
      FPTR_MISSES.increment();
    }
    return st;
  }

  /** Completed ForeignPtr fast installs (test observability). */
  public static long foreignPtrFastHits() {
    return FPTR_HITS.sum();
  }

  /** ForeignPtr installs declined to the worker body (test observability). */
  public static long foreignPtrFastMisses() {
    return FPTR_MISSES.sum();
  }

  /** Reset ForeignPtr counters (tests only). */
  public static void resetForeignPtrCountersForTest() {
    FPTR_HITS.reset();
    FPTR_MISSES.reset();
  }
}
