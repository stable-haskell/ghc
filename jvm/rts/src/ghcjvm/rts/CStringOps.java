// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;

/** Bounded runtime support for GHC's {@code cstringLength#} operation. */
public final class CStringOps {
  private CStringOps() {}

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
  static String decodeCString(Addr address) {
    if (address == null) {
      throw refused("cstring with null Addr");
    }
    if (address.profile() == Addr.Profile.STATIC) {
      if (!(address.owner instanceof byte[] payload)) {
        throw refused("cstring with malformed STATIC owner");
      }
      long start = address.token;
      if (start < 0 || start > payload.length) {
        throw new IndexOutOfBoundsException("cstring STATIC offset out of span: " + start);
      }
      int i = (int) start;
      while (i < payload.length && payload[i] != 0) {
        i++;
        if (i - (int) start > MAX_PANIC_CSTRING_BYTES) {
          throw new IllegalArgumentException(
              "CStringOps: C string exceeds maximum diagnostic length");
        }
      }
      return strictUtf8(payload, (int) start, i - (int) start);
    }
    if (address.profile() != Addr.Profile.NATIVE || !(address.owner instanceof NativeSegment owner)) {
      throw refused("cstring requires STATIC or NATIVE Addr, got " + address.profile());
    }

    // A zero-span lease validates the base and pins the owner without
    // rejecting lifted cells beyond a NUL that may occur earlier in the span.
    NativeOpLease lease = NativeOpLease.acquireSpan(address, 0);
    try {
      long start = address.token;
      long size = owner.byteSize();
      if (start < 0 || start > size) {
        throw new IndexOutOfBoundsException("cstring NATIVE offset out of span: " + start);
      }
      java.io.ByteArrayOutputStream bytes = new java.io.ByteArrayOutputStream();
      long remaining = size - start;
      for (long i = 0; i < remaining; i++) {
        long at = start + i;
        address.refuseIfLiftedIntersect("cstring", at, 1);
        byte b = owner.getByte(at);
        if (b == 0) {
          return strictUtf8(bytes.toByteArray(), 0, bytes.size());
        }
        bytes.write(b);
        if (bytes.size() > MAX_PANIC_CSTRING_BYTES) {
          throw new IllegalArgumentException(
              "CStringOps: C string exceeds maximum diagnostic length");
        }
      }
      throw new IndexOutOfBoundsException(
          "cstring NATIVE span has no in-span NUL (" + remaining + " bytes)");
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
      throw new IllegalArgumentException(
          "cstring is not valid UTF-8" + (e.getMessage() != null ? ": " + e.getMessage() : ""));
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
    return f.fault("Oops!  Entered absent arg " + msg);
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
        throw new IndexOutOfBoundsException("strlen STATIC offset out of span: " + start);
      }
      int i = (int) start;
      while (i < payload.length && payload[i] != 0) {
        i++;
      }
      return (long) i - start;
    }
    if (address.profile() != Addr.Profile.NATIVE || !(address.owner instanceof NativeSegment owner)) {
      throw refused("strlen requires STATIC or NATIVE Addr, got " + address.profile());
    }

    // A zero-span lease validates the base and pins the owner without
    // rejecting lifted cells beyond a NUL that may occur earlier in the span.
    NativeOpLease lease = NativeOpLease.acquireSpan(address, 0);
    try {
      long start = address.token;
      long size = owner.byteSize();
      // acquireSpan already validates this exact base. Keep the subtraction
      // locally explicit: scan bounds and every address sum stay in range.
      if (start < 0 || start > size) {
        throw new IndexOutOfBoundsException("strlen NATIVE offset out of span: " + start);
      }
      long remaining = size - start;
      for (long i = 0; i < remaining; i++) {
        long at = start + i;
        address.refuseIfLiftedIntersect("strlen", at, 1);
        if (owner.getByte(at) == 0) {
          return i;
        }
      }
      throw new IndexOutOfBoundsException(
          "strlen NATIVE span has no in-span NUL (" + remaining + " bytes)");
    } finally {
      lease.release();
    }
  }

  private static IllegalStateException refused(String detail) {
    return new IllegalStateException("REFUSED: " + detail);
  }
}
