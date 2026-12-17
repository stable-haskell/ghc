// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Fail-closed RTS support for link-refused Pixel closures: error raising,
 * stderr diagnostics, bounded GC hooks, MVar try-put, and Control.Monad
 * thunk fast helpers (Goal 0005 lane w255-05).
 *
 * <p>Each method below names a codegen link target for which no linked
 * Haskell closure exists in the current Pixel closure set. Instead of
 * letting generated code die with a JVM linkage error ({@code
 * NoSuchMethodError} / {@code UnsatisfiedLinkError}) or a raw JVM crash,
 * the lowering maps those references onto these spec-faithful Java legs:
 * Haskell failures surface as Haskell values/exceptions, diagnostics go
 * to fd 2, and GC entry points stay advisory-only.
 *
 * <p>Failure policy: contract violations (null fibers, null cells, null
 * formats) refuse loudly with {@link NullPointerException} naming the
 * argument; malformed format strings degrade to a literal emission (the
 * diagnostic itself must never crash the RTS); host GC hints are
 * best-effort and never throw.
 *
 * <p>INV-HEAP-002: the host JVM owns physical allocation and reclamation.
 * {@link #performGC} / {@link #performMajorGC} only record an advisory
 * request and issue a best-effort {@code System.gc()} hint. They never
 * force collection, never assume collection happened, and never crash
 * when the host ignores the hint.
 */
public final class RtsErrorAndMonadOps {
  private RtsErrorAndMonadOps() {}

  /** Haskell {@code ErrorCall} tag carried by {@link #absentSumFieldError}. */
  public static final String ERROR_CALL_TAG = "ErrorCall";

  /** Rendered text of the no-argument {@link #absentSumFieldError}. */
  public static final String ABSENT_SUM_FIELD_MESSAGE = "absent sum field";

  /**
   * Raises {@code Control.Exception.Base.absentSumFieldError} as a clean
   * Haskell {@code ErrorCall} instead of a JVM crash or link refusal.
   *
   * <p>Returns the exception so generated code throws it at the use
   * site ({@code throw RtsErrorAndMonadOps.absentSumFieldError()}).
   * The tag is {@code ErrorCall} and the payload is the canonical
   * message; the top handler renders it like any other Haskell error.
   *
   * @return the {@code ErrorCall} failure to throw; never null
   */
  public static HaskellRuntimeException absentSumFieldError() {
    return new HaskellRuntimeException(ERROR_CALL_TAG, ABSENT_SUM_FIELD_MESSAGE);
  }

  /**
   * Field-naming variant of {@link #absentSumFieldError()}.
   *
   * @param field the absent sum field name; null refuses closed
   * @return the {@code ErrorCall} failure to throw; never null
   * @throws NullPointerException when {@code field} is null
   */
  public static HaskellRuntimeException absentSumFieldError(String field) {
    if (field == null) {
      throw new NullPointerException("field");
    }
    if (field.isEmpty()) {
      return absentSumFieldError();
    }
    return new HaskellRuntimeException(
        ERROR_CALL_TAG, ABSENT_SUM_FIELD_MESSAGE + ": " + field);
  }

  /**
   * Formatted stderr diagnostic ({@code debugBelch} C leg, String level).
   *
   * <p>The format follows {@link String#format} conversions. A malformed
   * format never crashes the RTS: the raw format text is emitted
   * literally instead. The rendered bytes are emitted verbatim on
   * {@link System#err} (UTF-8), flushed before return: native
   * {@code debugBelch} routes to {@code rtsDebugMsgFn} (no program
   * prefix, no added LF), so callers that want a newline carry it in
   * the format itself, exactly as {@code Trace.traceIO}'s
   * {@code "%s\n"} does.
   *
   * @param fmt the format string; null refuses closed
   * @param args format arguments; a null array refuses closed, null
   *     elements render as {@code "null"}
   * @throws NullPointerException when {@code fmt} or {@code args} is null
   */
  public static void debugBelch(String fmt, Object... args) {
    if (fmt == null) {
      throw new NullPointerException("fmt");
    }
    if (args == null) {
      throw new NullPointerException("args");
    }
    String rendered;
    try {
      rendered = String.format(fmt, args);
    } catch (RuntimeException malformed) {
      // W306: malformed conversions (IllegalFormatException family) and
      // arguments whose rendering itself throws both degrade to the
      // literal format: the diagnostic path must never crash the RTS
      // (a throwing toString previously escaped as a bogus fault).
      rendered = fmt;
    }
    emitVerbatim(rendered);
  }

  /**
   * Two-string stderr diagnostic (String level). Emits {@code s + t}
   * plus a single {@code '\n'} on {@link System#err} (UTF-8), flushed
   * before return. This is the error-shaped helper (its caller builds
   * any program prefix into {@code s}), not the verbatim C
   * {@code debugBelch} leg; the FFI-faithful debug legs are
   * {@link #debugBelch(String, Object...)} here and
   * {@code ErrorBelchOps.debugBelch2}.
   *
   * @param s the first string; null refuses closed
   * @param t the second string; null refuses closed
   * @throws NullPointerException when {@code s} or {@code t} is null
   */
  public static void debugBelch2(String s, String t) {
    if (s == null) {
      throw new NullPointerException("s");
    }
    if (t == null) {
      throw new NullPointerException("t");
    }
    emitLine(s + t);
  }

  /** Advisory GC requests observed since process start. */
  private static final AtomicLong GC_HINTS = new AtomicLong();

  /** Advisory major-GC requests observed since process start. */
  private static final AtomicLong MAJOR_GC_HINTS = new AtomicLong();

  /**
   * Bounded {@code performGC} hook (INV-HEAP-002). Records one advisory
   * request and issues a best-effort {@code System.gc()} hint. Never
   * assumes collection happened; never throws.
   */
  public static void performGC() {
    GC_HINTS.incrementAndGet();
    System.gc();
  }

  /**
   * Bounded {@code performMajorGC} hook (INV-HEAP-002). Same advisory
   * contract as {@link #performGC}; the host JVM has no nursery/major
   * distinction observable from here, so both legs issue the same hint.
   * Never throws.
   */
  public static void performMajorGC() {
    MAJOR_GC_HINTS.incrementAndGet();
    System.gc();
  }

  /** Number of {@link #performGC} requests observed. */
  public static long gcHintCount() {
    return GC_HINTS.get();
  }

  /** Number of {@link #performMajorGC} requests observed. */
  public static long majorGcHintCount() {
    return MAJOR_GC_HINTS.get();
  }

  /** Advisory blocking-major-GC requests observed since process start. */
  private static final AtomicLong BLOCKING_MAJOR_GC_HINTS = new AtomicLong();

  /**
   * Bounded {@code performBlockingMajorGC} hook (INV-HEAP-002): the
   * third {@code System.Mem} GC entry point, completing the
   * {@code performGC} / {@code performMajorGC} trio this class already
   * legs. The compiler's direct-worker lane documented this leg as
   * absent ({@code performBlockingMajorGC has no leg there and stays
   * on the eager path}): a {@code $jvmDirect} body naming it had no
   * synchronous RTS target and always deoptimized to the eager
   * {@code Weak.performGc} yield. Same advisory contract as its
   * siblings: record one request, issue a best-effort {@code
   * System.gc()} hint, never assume collection happened, never throw.
   * "Blocking" is a GHC-side scheduling property (the eager path
   * still services the owed weak pass at its safe point); this leg
   * claims no host-JVM blocking guarantee beyond the hint.
   */
  public static void performBlockingMajorGC() {
    BLOCKING_MAJOR_GC_HINTS.incrementAndGet();
    System.gc();
  }

  /** Number of {@link #performBlockingMajorGC} requests observed. */
  public static long blockingMajorGcHintCount() {
    return BLOCKING_MAJOR_GC_HINTS.get();
  }

  /**
   * W258-05: the {@code __hscore_set_errno} leg ({@code
   * GHC.Internal.Foreign.C.Error.resetErrno}, job-1692: the missing
   * worker-lowering target behind four {@code resetErrno1} failures).
   * Writes the calling Haskell thread's device errno cell (the bound
   * fiber's cell, else the calling host thread's cell), exactly like C
   * sets {@code errno}. Synchronous, never parks, never throws on
   * in-lane input; the write itself is the errno effect.
   *
   * @param value the errno to record; must fit the int32 lane
   * @throws IllegalStateException with {@code REFUSED} when {@code
   *     value} lies outside the int32 lane
   */
  public static void __hscore_set_errno(long value) {
    if (value != (int) value) {
      throw refuseSetErrno(value);
    }
    DeviceErrno.set((int) value);
  }

  /**
   * W258-05: the {@code __hscore_get_errno} leg (the read twin of
   * {@link #__hscore_set_errno}). Reads the calling Haskell thread's
   * device errno cell without touching it. Total: never throws, never
   * parks.
   *
   * @return the calling thread's errno as a C int
   */
  public static int __hscore_get_errno() {
    return DeviceErrno.get();
  }

  /** W258-05: cold out-of-lane errno refusal (kept out of the hot setter). */
  private static IllegalStateException refuseSetErrno(long value) {
    return new IllegalStateException(
        "REFUSED: RtsErrorAndMonadOps __hscore_set_errno value " + value
            + " outside the int32 lane");
  }

  /**
   * Link leg for the otherwise link-refused {@code hs_tryPutMVar,} Pixel
   * closure: synchronous fast try-put, spec-faithful to
   * {@code tryPutMVar} (true when the value was installed, false on a
   * full cell or any fast-path miss that must take the slow path).
   *
   * <p>A null {@code value} is accepted (stored via the cell encoding,
   * exactly like the direct {@code MVar} fast path). Null fiber or cell
   * refuse closed instead of crashing.
   *
   * @param f the calling fiber; null refuses closed
   * @param mvar the target cell; null refuses closed
   * @param value the value to install; null is accepted
   * @return true when the value was installed without parking
   * @throws NullPointerException when {@code f} or {@code mvar} is null
   */
  public static boolean hsTryPutMVar002C(Fiber f, MVar mvar, Object value) {
    if (f == null) {
      throw new NullPointerException("f");
    }
    if (mvar == null) {
      throw new NullPointerException("mvar");
    }
    return mvar.tryPutSyncFast(f, value);
  }

  /**
   * {@code Control.Monad} thunk fast helper: true exactly when {@code x}
   * needs no forcing. Non-thunk values are WHNF by construction; a
   * {@link Thunk} counts when {@link Thunk#isEvaluatedAcquire()} holds.
   * W295-p03: the pre-fix raw {@code stateAcquire() == INDIRECTION}
   * test missed evaluated carriers (boxed payloads, scalar markers,
   * collisions), so published thunks read as unevaluated. Never
   * forces, never mutates.
   *
   * @param x the value to test; null refuses closed
   * @return true when {@code x} is already a value
   * @throws NullPointerException when {@code x} is null
   */
  public static boolean thunkIsEvaluated(Object x) {
    if (x == null) {
      throw new NullPointerException("x");
    }
    return !(x instanceof Thunk t) || t.isEvaluatedAcquire();
  }

  /**
   * {@code Control.Monad} thunk fast helper: one-step indirection
   * chase. An evaluated {@link Thunk} yields its published payload
   * (carrier-unboxed via {@link Thunk#payload()}); anything else
   * rides through unchanged. W295-p03: same evaluated-carrier fix as
   * {@link #thunkIsEvaluated}. Never forces, never mutates.
   *
   * @param x the value to peek through; null refuses closed
   * @return the payload of an evaluated thunk, else {@code x} itself
   * @throws NullPointerException when {@code x} is null
   */
  public static Object thunkFastPayload(Object x) {
    if (x == null) {
      throw new NullPointerException("x");
    }
    if (x instanceof Thunk t && t.isEvaluatedAcquire()) {
      return t.payload();
    }
    return x;
  }

  /**
   * W267-04: validates a static-pointer key ({@code GHC.StaticPtr.StaticKey},
   * a two-word fingerprint) and returns a defensive copy. The
   * {@code CgStaticPointers}/{@code DsStaticPointers}/
   * {@code GcStaticPointers} pixel lane reaches
   * {@code GHC.Internal.StaticPtr.unsafeLookupStaticPtr} through this
   * word-pair shape (native leg: {@code hs_spt_lookup}); a malformed key
   * must refuse closed here instead of indexing a truncated fingerprint
   * into the static-pointer table.
   *
   * @param key the two-word fingerprint; null refuses closed
   * @return a copy of {@code key}; never the caller's array
   * @throws NullPointerException when {@code key} is null
   * @throws IllegalArgumentException with {@code REFUSED} when
   *     {@code key.length != 2}
   */
  public static long[] requireStaticKey(long[] key) {
    if (key == null) {
      throw new NullPointerException("key");
    }
    if (key.length != 2) {
      throw new IllegalArgumentException(
          "REFUSED: RtsErrorAndMonadOps requireStaticKey length " + key.length
              + " (a StaticKey is exactly two fingerprint words)");
    }
    return key.clone();
  }

  /**
   * W267-04: fingerprint equality for {@link #requireStaticKey}-shaped
   * keys. Both keys are validated first (null or wrong length refuses
   * closed, never a silent mismatch); equal fingerprints compare true.
   *
   * @param a the first key; null refuses closed
   * @param b the second key; null refuses closed
   * @return true exactly when both fingerprint words agree
   */
  public static boolean staticKeyEquals(long[] a, long[] b) {
    return Arrays.equals(requireStaticKey(a), requireStaticKey(b));
  }

  /**
   * W267-04: fail-closed static-pointer lookup over a registered
   * fingerprint/closure pair, mirroring the {@code hs_spt_lookup} miss
   * contract: a fingerprint miss returns null (the Haskell {@code Maybe}
   * {@code Nothing} leg), a hit returns the registered closure. A null
   * registered closure is a contract violation, not a miss: it refuses
   * closed instead of masquerading as an absent static pointer.
   *
   * @param key the lookup fingerprint; null refuses closed
   * @param registeredKey the registered fingerprint; null refuses closed
   * @param registered the closure registered under
   *     {@code registeredKey}; null refuses closed on a hit
   * @return {@code registered} on a fingerprint hit, null on a miss
   * @throws NullPointerException when any argument in contract position
   *     is null (keys always; {@code registered} on a hit)
   * @throws IllegalArgumentException with {@code REFUSED} when a key is
   *     not exactly two words
   */
  public static Object lookupStaticPtr(long[] key, long[] registeredKey, Object registered) {
    if (!staticKeyEquals(key, registeredKey)) {
      return null;
    }
    if (registered == null) {
      throw new NullPointerException("registered");
    }
    return registered;
  }

  /**
   * W269 stdout twin of the stderr {@code debugErrLn} leg ({@code
   * GHC.Internal.Debug.debugLn}: {@code MutableByteArray# -> IO ()},
   * NUL-terminated message). Writes the bytes before the first NUL
   * plus a single {@code '\n'} to {@link System#out} (UTF-8 shell),
   * flushed before return; a payload with no NUL decodes whole.
   * Routing stdout diagnostics here (never to stderr) keeps generated
   * stdout byte-identical.
   *
   * @param msg the NUL-terminated message bytes; null refuses closed
   * @throws NullPointerException when {@code msg} is null
   */
  public static void debugLn(byte[] msg) {
    emitDebugLine(System.out, msg);
  }

  /**
   * Raw-byte stderr twin of {@link #debugLn} ({@code
   * GHC.Internal.Debug.debugErrLn}: {@code MutableByteArray# -> IO ()},
   * NUL-terminated message). Writes the bytes before the first NUL
   * plus a single {@code '\n'} to {@link System#err}, flushed before
   * return; a payload with no NUL writes whole. Unlike the {@code
   * ErrorBelchOps.debugErrLn} leg, which decodes the payload to a
   * {@code String} first, no charset decode/re-encode happens here,
   * so non-UTF-8 bytes survive exactly (native {@code fprintf(stderr,
   * "%s\n", s)} byte fidelity).
   *
   * @param msg the NUL-terminated message bytes; null refuses closed
   * @throws NullPointerException when {@code msg} is null
   */
  public static void debugErrLn(byte[] msg) {
    emitDebugLine(System.err, msg);
  }

  private static void emitDebugLine(java.io.PrintStream stream, byte[] msg) {
    if (msg == null) {
      throw new NullPointerException("msg");
    }
    int end = 0;
    while (end < msg.length && msg[end] != 0) {
      end++;
    }
    byte[] line = new byte[end + 1];
    System.arraycopy(msg, 0, line, 0, end);
    line[end] = '\n';
    synchronized (stream) {
      stream.write(line, 0, line.length);
      stream.flush();
    }
  }

  /** Emits UTF-8 bytes verbatim to stderr, flushed (no added LF). */
  private static void emitVerbatim(String body) {
    byte[] raw = body.getBytes(StandardCharsets.UTF_8);
    synchronized (System.err) {
      System.err.write(raw, 0, raw.length);
      System.err.flush();
    }
  }

  /** Emits one UTF-8 line plus {@code '\n'} to stderr, flushed. */
  private static void emitLine(String body) {
    byte[] raw = body.getBytes(StandardCharsets.UTF_8);
    byte[] line = new byte[raw.length + 1];
    System.arraycopy(raw, 0, line, 0, raw.length);
    line[raw.length] = '\n';
    synchronized (System.err) {
      System.err.write(line, 0, line.length);
      System.err.flush();
    }
  }
}
