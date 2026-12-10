// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;

/**
 * Bounded runtime support for GHC's {@code cstringLength#} operation, plus the
 * Wave 19-2 fused {@code unpackCString#} family intrinsics (bulk spine builds
 * and the {@code unpackFoldrCString#} index driver).
 *
 * <p>Fast-path contract (fail-closed): every {@code try*} entry returns either
 * the exact value the reference {@code GHC.Internal.CString} Haskell body
 * would produce, or {@link #UNPACK_MISS} (the caller runs the reference body).
 * A miss is returned — never a fault, never a partial value — for any
 * non-{@code byte[]} owner (NATIVE segments keep exact lazy semantics for
 * infinite/unterminated FFI buffers), out-of-range tokens, spans over
 * {@link #MAX_FUSED_BYTES} bytes, truncated UTF-8 tails, low fiber fuel, or a
 * pending async/inbox yield. STATIC payloads always terminate (virtual NUL at
 * the payload end), so an eligible bulk build is total.
 */
public final class CStringOps {
  private CStringOps() {}

  /**
   * Miss sentinel for the fused unpack call-site hook: the reference Haskell
   * body must run. A unique identity object (never a valid {@code [Char]}
   * spine, never {@code null}); callers compare by reference.
   */
  public static final Object UNPACK_MISS = new Object();

  /**
   * Eligibility bound for one fused build: spans longer than this fall back
   * to the reference body, preserving exact laziness for huge strings (a
   * {@code head} on a multi-megabyte literal allocates O(1) on the reference
   * path). The bound also caps the scratch decode buffer (one {@code int}
   * per byte) and the per-call allocation charge.
   */
  static final int MAX_FUSED_BYTES = 4096;

  /**
   * Diagnostic bound for {@code panic} / {@code absentError} message
   * decodes (STATIC and NATIVE alike). An unterminated huge span refuses
   * with {@link IllegalArgumentException} once it exceeds this length,
   * before accumulation can exhaust the heap.
   */
  private static final int MAX_PANIC_CSTRING_BYTES = 65536;

  /**
   * Decodes the NUL-terminated byte string at {@code address} as strict
   * UTF-8 (single-byte ISO-8859-1 content is valid UTF-8 by construction).
   * A STATIC address has its documented virtual NUL at the payload end.
   * NATIVE callers keep the bytes stable for this call; the owner lease
   * prevents close, not mutation. Malformed input throws
   * {@link IllegalArgumentException} (a {@link RuntimeException}); callers
   * fault with its message.
   */
  public static String decodeCString(Addr address) {
    if (address == null) {
      throw refused("cstring with null Addr");
    }
    if (address.profile() == Addr.Profile.STATIC) {
      if (!(address.owner instanceof byte[] payload)) {
        throw refused("cstring with malformed STATIC owner");
      }
      long start = address.token;
      if (start < 0 || start > payload.length) {
        throw staticOffsetOutOfSpan("cstring", start);
      }
      // B3 (perf-math-float-b3): word-at-a-time NUL scan. The scan stays
      // bounded exactly like the former byte loop: at most
      // MAX_PANIC_CSTRING_BYTES + 1 bytes are inspected, and a NUL past
      // that bound refuses identically (first-NUL index minus start is
      // what the old loop effectively tested on its way out).
      int s = (int) start;
      int limit = payload.length - s > MAX_PANIC_CSTRING_BYTES
          ? s + MAX_PANIC_CSTRING_BYTES + 1 : payload.length;
      int nul = staticNulIndex(payload, s, limit);
      if (nul - s > MAX_PANIC_CSTRING_BYTES) {
        throw new IllegalArgumentException(
            "CStringOps: C string exceeds maximum diagnostic length");
      }
      return strictUtf8(payload, s, nul - s);
    }
    if (address.profile() != Addr.Profile.NATIVE || !(address.owner instanceof NativeSegment owner)) {
      throw staticOrNativeRefused("cstring", address.profile());
    }
    return decodeNativeCString(address, owner);
  }

  /**
   * B3: the NATIVE scan-and-copy arm of {@link #decodeCString}, outlined so
   * the entry fits the C2 inline budget. Two passes over the span: first
   * the NUL scan (with the per-byte lifted-cell check and the same
   * diagnostic-length bound as the former byte loop), then one exact-size
   * copy instead of the former growable buffer plus copy. Identical bytes,
   * identical refusals, identical check order (the lifted-cell check runs
   * on both passes, fail-closed either way).
   */
  private static String decodeNativeCString(Addr address, NativeSegment owner) {
    // A zero-span lease validates the base and pins the owner without
    // rejecting lifted cells beyond a NUL that may occur earlier in the span.
    NativeOpLease lease = NativeOpLease.acquireSpan(address, 0);
    try {
      long start = address.token;
      long size = owner.byteSize();
      if (start < 0 || start > size) {
        throw nativeOffsetOutOfSpan("cstring", start);
      }
      long remaining = size - start;
      long len = 0;
      while (len < remaining) {
        long at = start + len;
        address.refuseIfLiftedIntersect("cstring", at, 1);
        if (owner.getByte(at) == 0) {
          break;
        }
        len++;
        if (len > MAX_PANIC_CSTRING_BYTES) {
          throw exceedsDiagnosticLength();
        }
      }
      if (len == remaining) {
        throw nativeNoNul("cstring", remaining);
      }
      byte[] bytes = new byte[(int) len];
      for (long i = 0; i < len; i++) {
        long at = start + i;
        address.refuseIfLiftedIntersect("cstring", at, 1);
        bytes[(int) i] = owner.getByte(at);
      }
      return strictUtf8(bytes, 0, (int) len);
    } finally {
      lease.release();
    }
  }

  /** Strict UTF-8 decode; malformed input throws {@link IllegalArgumentException}. */
  private static String strictUtf8(byte[] bytes, int off, int len) {
    try {
      return StandardCharsets.UTF_8.newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT)
          .decode(ByteBuffer.wrap(bytes, off, len))
          .toString();
    } catch (CharacterCodingException e) {
      // B3: the diagnostic concat lives in a cold builder.
      throw invalidUtf8(e);
    }
  }

  /**
   * GHC's {@code stg_paniczh}: fault the fiber with the NUL-terminated
   * message at {@code address}. A decode failure faults with the
   * exception message instead. Returns {@link Abi#FAULT}.
   */
  public static int panic(Fiber f, Addr address) {
    if (f == null) {
      throw refused("panic with null Fiber");
    }
    final String msg;
    try {
      msg = decodeCString(address);
    } catch (RuntimeException e) {
      return f.fault(e.getMessage());
    }
    return f.fault(msg);
  }

  /**
   * GHC's {@code stg_absentErrorzh}: fault the fiber with {@code
   * "Oops!  Entered absent arg "} plus the NUL-terminated message at
   * {@code address}. A decode failure faults with the exception message
   * instead. Returns {@link Abi#FAULT}.
   */
  public static int absentError(Fiber f, Addr address) {
    if (f == null) {
      throw refused("absentError with null Fiber");
    }
    final String msg;
    try {
      msg = decodeCString(address);
    } catch (RuntimeException e) {
      return f.fault(e.getMessage());
    }
    // B3: the absent-arg rendering concat lives in a cold builder.
    return f.fault(absentMessage(msg));
  }

  /**
   * Returns the byte length before the first NUL. A STATIC address has its
   * documented virtual NUL at the payload end. NATIVE callers must keep the
   * bytes stable for this call; the owner lease prevents close, not mutation.
   */
  public static long strlen(Addr address) {
    if (address == null) {
      throw refused("strlen with null Addr");
    }
    if (address.profile() == Addr.Profile.STATIC) {
      if (!(address.owner instanceof byte[] payload)) {
        throw refused("strlen with malformed STATIC owner");
      }
      long start = address.token;
      if (start < 0 || start > payload.length) {
        throw staticOffsetOutOfSpan("strlen", start);
      }
      // B3 (perf-math-float-b3): word-at-a-time NUL scan shared with
      // decodeCString; a span with no in-span NUL answers the payload end
      // (the virtual terminator), exactly like the former byte loop.
      return (long) staticNulIndex(payload, (int) start, payload.length) - start;
    }
    if (address.profile() != Addr.Profile.NATIVE || !(address.owner instanceof NativeSegment owner)) {
      throw staticOrNativeRefused("strlen", address.profile());
    }
    return strlenNative(address, owner);
  }

  /**
   * B3: the NATIVE scan arm of {@link #strlen}, outlined so the entry fits
   * the C2 inline budget. Identical bounds, checks, and refusals.
   */
  private static long strlenNative(Addr address, NativeSegment owner) {
    // A zero-span lease validates the base and pins the owner without
    // rejecting lifted cells beyond a NUL that may occur earlier in the span.
    NativeOpLease lease = NativeOpLease.acquireSpan(address, 0);
    try {
      long start = address.token;
      long size = owner.byteSize();
      // acquireSpan already validates this exact base. Keep the subtraction
      // locally explicit: scan bounds and every address sum stay in range.
      if (start < 0 || start > size) {
        throw nativeOffsetOutOfSpan("strlen", start);
      }
      long remaining = size - start;
      for (long i = 0; i < remaining; i++) {
        long at = start + i;
        address.refuseIfLiftedIntersect("strlen", at, 1);
        if (owner.getByte(at) == 0) {
          return i;
        }
      }
      throw nativeNoNul("strlen", remaining);
    } finally {
      lease.release();
    }
  }

  private static IllegalStateException refused(String detail) {
    return new IllegalStateException("REFUSED: " + detail);
  }

  /**
   * B3 cold diagnostic builders: every span/profile diagnostic concat lives
   * here so the hot entries carry zero invokedynamic string concats. All
   * messages are byte-identical to pre-B3.
   */
  private static IndexOutOfBoundsException staticOffsetOutOfSpan(String op, long start) {
    return new IndexOutOfBoundsException(op + " STATIC offset out of span: " + start);
  }

  private static IllegalStateException staticOrNativeRefused(String op, Addr.Profile profile) {
    return refused(op + " requires STATIC or NATIVE Addr, got " + profile);
  }

  private static IndexOutOfBoundsException nativeOffsetOutOfSpan(String op, long start) {
    return new IndexOutOfBoundsException(op + " NATIVE offset out of span: " + start);
  }

  private static IndexOutOfBoundsException nativeNoNul(String op, long remaining) {
    return new IndexOutOfBoundsException(
        op + " NATIVE span has no in-span NUL (" + remaining + " bytes)");
  }

  private static IllegalArgumentException exceedsDiagnosticLength() {
    return new IllegalArgumentException(
        "CStringOps: C string exceeds maximum diagnostic length");
  }

  private static IllegalArgumentException invalidUtf8(CharacterCodingException e) {
    String m = e.getMessage();
    return new IllegalArgumentException(
        "cstring is not valid UTF-8" + (m != null ? ": " + m : ""));
  }

  private static String absentMessage(String msg) {
    return "Oops!  Entered absent arg " + msg;
  }

  // ------------------------------------------------------- fused unpack (W19-2)

  /**
   * A STATIC {@code byte[]} window eligible for fused unpacking, packed as
   * {@code (start << 32) | end}, or {@code -1L} on a miss. Accepts exactly
   * the {@code byte[]}-owned STATIC shape the call-site hook passes (fresh
   * or {@code plusAddr#}-shifted tokens alike); the byte range is the
   * visible suffix {@code [token, len)}, whose end carries the documented
   * virtual NUL. Never throws: every out-of-range or oversized span is a
   * miss, so the reference body (which faults exactly) runs.
   */
  private static long fusedWindow(Object addrObj) {
    if (!(addrObj instanceof Addr a)) {
      return -1L;
    }
    if (!(a.owner instanceof byte[] payload)) {
      return -1L;
    }
    long start = a.token;
    long len = payload.length;
    if (start < 0 || start > len) {
      return -1L;
    }
    if (len - start > MAX_FUSED_BYTES) {
      return -1L;
    }
    return (start << 32) | (len & 0xFFFFFFFFL);
  }

  /**
   * B3 (perf-math-float-b3): the {@code byte[]} payload behind a fused
   * window hit. Call only after {@link #fusedWindow} returned
   * non-negative for the same {@code addrObj} (same single-threaded fiber
   * step, so the owner cannot change between the two calls); returns null
   * only for a non-{@code byte[]} owner, which the window check already
   * rejected. Splitting payload fetch from window validation this way
   * keeps every fused entry allocation-free: the former per-call heap
   * window buffer is gone, replaced by one packed {@code long}
   * ({@code start} in the high 32 bits, {@code end} in the low 32; both
   * always fit {@code int} because they bound a {@code byte[]} index
   * range).
   */
  private static byte[] fusedPayloadOf(Object addrObj) {
    if (addrObj instanceof Addr a && a.owner instanceof byte[] payload) {
      return payload;
    }
    return null;
  }

  /**
   * B3 (perf-math-float-b3): index of the first NUL byte in
   * {@code payload[start, end)}, word-at-a-time. Each iteration loads 8
   * bytes as one little-endian word and tests them jointly with the
   * classic zero-byte fold
   * ({@code (w - 0x01..01) & ~w & 0x80..80}); a nonzero mask pinpoints
   * the first NUL via {@link Long#numberOfTrailingZeros}, and a byte tail
   * covers the remainder. Never reads past {@code end}, so the virtual
   * NUL at a STATIC payload end terminates exactly like the byte loop: a
   * span with no in-span NUL answers {@code end}. Callers must pass
   * {@code 0 <= start <= end <= payload.length}.
   */
  private static int staticNulIndex(byte[] payload, int start, int end) {
    int i = start;
    int wordEnd = start + ((end - start) & ~7);
    while (i < wordEnd) {
      long word = ((long) (payload[i] & 0xFF))
          | ((long) (payload[i + 1] & 0xFF) << 8)
          | ((long) (payload[i + 2] & 0xFF) << 16)
          | ((long) (payload[i + 3] & 0xFF) << 24)
          | ((long) (payload[i + 4] & 0xFF) << 32)
          | ((long) (payload[i + 5] & 0xFF) << 40)
          | ((long) (payload[i + 6] & 0xFF) << 48)
          | ((long) (payload[i + 7] & 0xFF) << 56);
      long hasZero = (word - 0x0101010101010101L) & ~word & 0x8080808080808080L;
      if (hasZero != 0L) {
        return i + (Long.numberOfTrailingZeros(hasZero) >>> 3);
      }
      i += 8;
    }
    while (i < end && payload[i] != 0) {
      i++;
    }
    return i;
  }

  /**
   * GHC {@code getByteCount} bit-for-bit: lead-byte width class of one
   * {@code indexCharOffAddr#} unit (unsigned 0..255). A bare {@code 0x00}
   * still classifies as one byte; termination is decided by the caller on
   * the raw byte, exactly like the reference body (so modified-UTF-8
   * {@code 0xC0 0x80} decodes to a {@code 0} element instead of
   * terminating).
   */
  private static int byteCount(int b0) {
    if (b0 <= 0x7F) {
      return 1;
    }
    if (b0 <= 0xDF) {
      return 2;
    }
    if (b0 <= 0xEF) {
      return 3;
    }
    return 4;
  }

  /**
   * GHC {@code unpackUtf8Char#} bit-for-bit over unsigned byte units: the
   * 32-bit wrap-free formulae from {@code GHC.Internal.CString} (no input
   * overflows: the largest four-byte value is under 2^23). Continuation
   * units are in-span (checked by the caller); each contributes
   * {@code unit - 0x80}, matching {@code ord# (indexCharOffAddr# ...) -#
   * 0x80#}.
   */
  private static int decodeUtf8(byte[] payload, int at, int width) {
    int b0 = payload[at] & 0xFF;
    return switch (width) {
      case 1 -> b0;
      case 2 -> ((b0 - 0xC0) << 6) + ((payload[at + 1] & 0xFF) - 0x80);
      case 3 -> ((b0 - 0xE0) << 12)
          + (((payload[at + 1] & 0xFF) - 0x80) << 6)
          + ((payload[at + 2] & 0xFF) - 0x80);
      default -> ((b0 - 0xF0) << 18)
          + (((payload[at + 1] & 0xFF) - 0x80) << 12)
          + (((payload[at + 2] & 0xFF) - 0x80) << 6)
          + ((payload[at + 3] & 0xFF) - 0x80);
    };
  }

  /**
   * Decode one NUL-terminated fused window into codepoints. Latin-1 copies
   * unsigned byte units ({@code indexCharOffAddr#} zero-extends); UTF-8
   * follows {@code getByteCount}/{@code unpackUtf8Char#}. Returns the
   * element count, or -1 on a miss (truncated multi-byte tail: the
   * reference body reads the virtual NUL/past-end there and faults
   * exactly, so only it may run).
   */
  private static int decodeWindow(byte[] payload, int start, int end, boolean utf8, int[] out) {
    int n = 0;
    int i = start;
    while (i < end) {
      int b0 = payload[i] & 0xFF;
      if (b0 == 0) {
        return n;
      }
      if (!utf8) {
        out[n++] = b0;
        i++;
        continue;
      }
      int w = byteCount(b0);
      if (i + w > end) {
        return -1;
      }
      out[n++] = decodeUtf8(payload, i, w);
      i += w;
    }
    return n;
  }

  /**
   * Fiber guard shared by every fused entry: low fuel or a pending
   * async/inbox yield is a miss, so preemption and delivery stay on the
   * reference path (which reaches the same safe points per element). Uses
   * the exact dispatcher poll condition ({@link ListOps#yieldNow}).
   */
  private static boolean mustYield(Fiber f) {
    return f == null || ListOps.yieldNow(f);
  }

  // Note [B3 RTS BCO Cstr Perf]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~
  // This slice removes the last per-call scratch allocations and the last
  // hot-loop invokedynamic string concatenations across the untouched
  // RTS ABI/Addr/BCO/CString/CharPred surface (Goal 0005 perf-parity):
  // the three Latin-1 fused unpack entries below build their spines
  // directly off the STATIC payload (one cons cell plus one
  // {@code Con.boxChar} per byte, right-to-left over
  // {@code [start, nulEnd)} where {@code nulEnd} is the shared
  // word-at-a-time {@code staticNulIndex} terminator) instead of routing
  // through a per-call {@code new int[]} scratch plus
  // {@code decodeWindow}. Latin-1 decoding is the identity (unsigned byte
  // units, NUL-terminated), so the direct build is bit-identical to the
  // retired scratch path, with identical miss contracts, fuel checks,
  // charges, and NUL-termination (in-span NUL or the virtual terminator
  // at the payload end). The modified-UTF-8 entries keep their exact-size
  // scratch (variable-width units need random access). The warmup refusal
  // diagnostics in {@link AotWarmupMain} move into cold builders (See
  // Note), so the 12000-round training loops carry zero invokedynamic
  // string concatenation. Every hot entry stays under the C2 325B
  // {@code FreqInlineSize} budget; all 100% general-purpose, no
  // benchmark, module, symbol, or constant special-casing, no new flags;
  // exact bounds, profile, and FFI refusal contracts unchanged.
  //
  /**
   * Build the {@code [Char]} spine right-to-left over decoded codepoints:
   * one {@code Con.R2} cons cell plus one {@code Con.boxChar} per element
   * (the {@code CHARLIKE} cache serves {@code 0..255} with zero box bytes,
   * matching the runtime's established sharing), then charge the exact
   * guest-logical bytes the reference body charges (cons plus box per
   * element, via the constructors' own {@link Info#chargeBytes}).
   */
  private static Object buildSpine(
      Fiber f, int[] cps, int n, Info consInfo, Info charInfo, Object tail) {
    Object acc = tail;
    for (int i = n - 1; i >= 0; i--) {
      acc = new Con.R2(consInfo, Con.boxChar(charInfo, (long) cps[i]), acc);
    }
    AllocationCharge.chargeAfterSuccess(f, (long) n * (consInfo.chargeBytes + charInfo.chargeBytes));
    f.fuel -= n;
    return acc;
  }

  /**
   * B3 (See Note [B3 RTS BCO Cstr Perf]): zero-scratch Latin-1 spine build
   * directly off the STATIC payload. Latin-1 decoding is the identity, so
   * consing right-to-left over {@code [start, nulEnd)} answers exactly
   * what the retired {@code new int[]} scratch plus {@code decodeWindow}
   * path answered, with the same charge and fuel accounting and no
   * allocation beyond the spine itself. Callers pass the shared
   * word-at-a-time {@code staticNulIndex} terminator ({@code nulEnd} is
   * the first in-span NUL, or {@code end} for the virtual terminator).
   */
  private static Object buildSpineLatin1(
      Fiber f, byte[] payload, int start, int nulEnd, Info consInfo, Info charInfo, Object tail) {
    Object acc = tail;
    for (int i = nulEnd - 1; i >= start; i--) {
      acc = new Con.R2(consInfo, Con.boxChar(charInfo, (long) (payload[i] & 0xFF)), acc);
    }
    int n = nulEnd - start;
    AllocationCharge.chargeAfterSuccess(f, (long) n * (consInfo.chargeBytes + charInfo.chargeBytes));
    f.fuel -= n;
    return acc;
  }

  /**
   * Fused {@code unpackCString#}: bulk Latin-1 spine over a STATIC
   * {@code byte[]} literal with zero {@code Addr.plus(1)} and zero thunk
   * allocations. Exact NUL termination (in-span or virtual at the payload
   * end); {@link #UNPACK_MISS} otherwise.
   */
  public static Object tryUnpackCString(
      Fiber f, Object addrObj, Info consInfo, Info charInfo, Object nil) {
    if (mustYield(f) || consInfo == null || charInfo == null || nil == null) {
      return UNPACK_MISS;
    }
    long window = fusedWindow(addrObj);
    if (window < 0L) {
      return UNPACK_MISS;
    }
    byte[] payload = fusedPayloadOf(addrObj);
    if (payload == null) {
      return UNPACK_MISS;
    }
    int start = (int) (window >>> 32);
    int end = (int) window;
    if (f.fuel < (end - start)) {
      return UNPACK_MISS;
    }
    int nulEnd = staticNulIndex(payload, start, end);
    return buildSpineLatin1(f, payload, start, nulEnd, consInfo, charInfo, nil);
  }

  /**
   * Fused {@code unpackCStringUtf8#}: bulk modified-UTF-8 spine (including
   * the {@code 0xC0 0x80} NUL element) with the same miss contract as
   * {@link #tryUnpackCString}.
   */
  public static Object tryUnpackCStringUtf8(
      Fiber f, Object addrObj, Info consInfo, Info charInfo, Object nil) {
    if (mustYield(f) || consInfo == null || charInfo == null || nil == null) {
      return UNPACK_MISS;
    }
    long window = fusedWindow(addrObj);
    if (window < 0L) {
      return UNPACK_MISS;
    }
    byte[] payload = fusedPayloadOf(addrObj);
    if (payload == null) {
      return UNPACK_MISS;
    }
    int start = (int) (window >>> 32);
    int end = (int) window;
    if (f.fuel < (end - start)) {
      return UNPACK_MISS;
    }
    int[] cps = new int[end - start];
    int n = decodeWindow(payload, start, end, true, cps);
    if (n < 0) {
      return UNPACK_MISS;
    }
    return buildSpine(f, cps, n, consInfo, charInfo, nil);
  }

  /**
   * Fused {@code unpackAppendCString#}: bulk Latin-1 spine with the
   * caller's tail (passed through untouched, never forced).
   */
  public static Object tryUnpackAppendCString(
      Fiber f, Object addrObj, Object rest, Info consInfo, Info charInfo) {
    if (mustYield(f) || consInfo == null || charInfo == null) {
      return UNPACK_MISS;
    }
    long window = fusedWindow(addrObj);
    if (window < 0L) {
      return UNPACK_MISS;
    }
    byte[] payload = fusedPayloadOf(addrObj);
    if (payload == null) {
      return UNPACK_MISS;
    }
    int start = (int) (window >>> 32);
    int end = (int) window;
    if (f.fuel < (end - start)) {
      return UNPACK_MISS;
    }
    // B3 (See Note [B3 RTS BCO Cstr Perf]): zero-scratch direct build.
    int nulEnd = staticNulIndex(payload, start, end);
    return buildSpineLatin1(f, payload, start, nulEnd, consInfo, charInfo, rest);
  }

  /**
   * Fused {@code unpackAppendCStringUtf8#}: bulk modified-UTF-8 spine with
   * the caller's tail.
   */
  public static Object tryUnpackAppendCStringUtf8(
      Fiber f, Object addrObj, Object rest, Info consInfo, Info charInfo) {
    if (mustYield(f) || consInfo == null || charInfo == null) {
      return UNPACK_MISS;
    }
    long window = fusedWindow(addrObj);
    if (window < 0L) {
      return UNPACK_MISS;
    }
    byte[] payload = fusedPayloadOf(addrObj);
    if (payload == null) {
      return UNPACK_MISS;
    }
    int start = (int) (window >>> 32);
    int end = (int) window;
    if (f.fuel < (end - start)) {
      return UNPACK_MISS;
    }
    int[] cps = new int[end - start];
    int n = decodeWindow(payload, start, end, true, cps);
    if (n < 0) {
      return UNPACK_MISS;
    }
    return buildSpine(f, cps, n, consInfo, charInfo, rest);
  }

  /**
   * Fused {@code unpackNBytes#}: exactly {@code n} Latin-1 elements (NUL
   * bytes, including the virtual terminator, decode as elements; the
   * reference body reads them the same way). A past-end span is a miss so
   * the reference body faults exactly; non-positive lengths answer the
   * shared nil, matching both reference equations.
   */
  public static Object tryUnpackNBytes(
      Fiber f, Object addrObj, long count, Info consInfo, Info charInfo, Object nil) {
    if (mustYield(f) || consInfo == null || charInfo == null || nil == null) {
      return UNPACK_MISS;
    }
    if (count <= 0) {
      return nil;
    }
    long window = fusedWindow(addrObj);
    if (window < 0L) {
      return UNPACK_MISS;
    }
    byte[] payload = fusedPayloadOf(addrObj);
    if (payload == null) {
      return UNPACK_MISS;
    }
    int start = (int) (window >>> 32);
    int end = (int) window;
    if (count > (long) (end - start) + 1L) {
      return UNPACK_MISS;
    }
    if (count > MAX_FUSED_BYTES) {
      return UNPACK_MISS;
    }
    if (f.fuel < count) {
      return UNPACK_MISS;
    }
    int n = (int) count;
    int[] cps = new int[n];
    for (int i = 0; i < n; i++) {
      int at = start + i;
      cps[i] = at < end ? payload[at] & 0xFF : 0;
    }
    return buildSpine(f, cps, n, consInfo, charInfo, nil);
  }

  /**
   * Application body for one fused {@code unpackFoldrCString#} step:
   * {@code fn char acc} through the generic {@link Apply#applyRR} entry,
   * so thunk/Pap/function consumers (including the {@code (:)} worker)
   * behave exactly as under the reference body. Each driver thunk is a
   * fresh updatable application (call-by-need sharing); the reference
   * body's re-entrant tail is the only intentional difference.
   */
  public static final class FoldrApply extends Code {
    private static final FoldrApply CODE = new FoldrApply();

    static final Info APP_INFO = Info.block(CODE, 0, Abi.THUNK, "<cstring-foldr-apply>", 0, 3, 0, 0);

    private FoldrApply() {}

    @Override
    public int run(int label, Fiber f) {
      Object fn = f.takeR(0);
      Object c = f.takeR(1);
      Object acc = f.takeR(2);
      return Apply.applyRR(f, fn, c, acc);
    }

    @Override
    public Info info(int label) {
      return APP_INFO;
    }
  }

  /**
   * Fused {@code unpackFoldrCString#} driver: steps an {@code int} index
   * over the STATIC {@code byte[]} window (zero {@code Addr.plus(1)}
   * and builds the right-nested {@code fn char acc} thunk spine eagerly.
   * Entering the head applies {@code fn} to the head char and the lazy
   * tail thunk — the same machine steps as the reference body — for any
   * consumer value; the reference body runs on any miss.
   */
  public static Object tryFoldrCString(
      Fiber f, Object addrObj, Object fn, Object z, Info charInfo) {
    if (mustYield(f) || charInfo == null || fn == null) {
      return UNPACK_MISS;
    }
    long window = fusedWindow(addrObj);
    if (window < 0L) {
      return UNPACK_MISS;
    }
    byte[] payload = fusedPayloadOf(addrObj);
    if (payload == null) {
      return UNPACK_MISS;
    }
    int start = (int) (window >>> 32);
    int end = (int) window;
    if (f.fuel < (end - start)) {
      return UNPACK_MISS;
    }
    // B3 (See Note [B3 RTS BCO Cstr Perf]): zero-scratch direct thunk
    // spine over the payload bytes (Latin-1 is the identity, so the
    // retired scratch plus decodeWindow round trip is skipped).
    int nulEnd = staticNulIndex(payload, start, end);
    Object acc = z;
    for (int i = nulEnd - 1; i >= start; i--) {
      acc = new Thunk(
          FoldrApply.APP_INFO, new long[0],
          new Object[] {fn, Con.boxChar(charInfo, (long) (payload[i] & 0xFF)), acc});
    }
    int n = nulEnd - start;
    AllocationCharge.chargeAfterSuccess(f, (long) n * charInfo.chargeBytes);
    f.fuel -= n;
    return acc;
  }

  /**
   * Fused {@code unpackFoldrCStringUtf8#} driver: the modified-UTF-8
   * variant of {@link #tryFoldrCString}.
   */
  public static Object tryFoldrCStringUtf8(
      Fiber f, Object addrObj, Object fn, Object z, Info charInfo) {
    if (mustYield(f) || charInfo == null || fn == null) {
      return UNPACK_MISS;
    }
    long window = fusedWindow(addrObj);
    if (window < 0L) {
      return UNPACK_MISS;
    }
    byte[] payload = fusedPayloadOf(addrObj);
    if (payload == null) {
      return UNPACK_MISS;
    }
    int start = (int) (window >>> 32);
    int end = (int) window;
    if (f.fuel < (end - start)) {
      return UNPACK_MISS;
    }
    int[] cps = new int[end - start];
    int n = decodeWindow(payload, start, end, true, cps);
    if (n < 0) {
      return UNPACK_MISS;
    }
    Object acc = z;
    for (int i = n - 1; i >= 0; i--) {
      acc = new Thunk(
          FoldrApply.APP_INFO, new long[0],
          new Object[] {fn, Con.boxChar(charInfo, (long) cps[i]), acc});
    }
    AllocationCharge.chargeAfterSuccess(f, (long) n * charInfo.chargeBytes);
    f.fuel -= n;
    return acc;
  }
}
