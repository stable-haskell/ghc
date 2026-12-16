// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Real libc {@code getgroups} leg for pinned unix-2.8.8.0
 * {@code System.Posix.User.getGroups} (and its ByteString twin, slot
 * groups58): {@code foreign import ccall unsafe "getgroups"
 * c_getgroups :: CInt -> Ptr CGid -> IO CInt} (pinned JSTG: args
 * int32/addr behind the state token, result rep int32). The pinned
 * callers use it exactly twice: first {@code c_getgroups 0 nullPtr}
 * to size the supplementary-group list, then into an
 * {@code allocaArray ngroups} buffer behind
 * {@code throwErrnoIfMinus1_} and {@code peekArray}. No
 * {@code setgroups} leg exists here; this class never changes the
 * process or user group membership, it only reads it.
 *
 * <p>Binding is lazy through {@link PosixLibcLookup#candidates()} with
 * FFM {@code captureCallState("errno")}, exactly like
 * {@link PosixReadlinkOps} / {@link PosixIdentityOps}: explicit
 * {@code libraryLookup} against the frozen candidates only, never
 * {@code defaultLookup}. {@code gid_t} is the 4-byte unsigned lane on
 * the pinned LP64 profiles, so an {@code int32} size spans
 * {@code size * 4} writable bytes. A -1 result publishes the captured
 * errno to {@link DeviceErrno} (EINVAL placeholder when the capture
 * is empty, EINTR on Java interrupt) and returns -1; success (the
 * group count, including a legitimate zero) preserves the errno cell
 * exactly, mirroring {@code throwErrnoIfMinus1_}.
 *
 * <p>Bounded Addr access before any downcall: a positive size needs a
 * live native writable span of at least {@code size * 4} bytes at a
 * 4-byte-aligned token (a read-only, closed, short, lifted-intersecting
 * or wrong-profile span refuses). Size zero is the pinned sizing
 * call and accepts the guest {@code nullAddr#} (passed to libc as the
 * FFM null segment), a Java null, or a live native span (passed as a
 * zero-length slice, which the kernel ignores at size zero); every
 * other profile refuses. Negative sizes refuse before any downcall.
 */
public final class PosixGroupsOps {
  private PosixGroupsOps() {}

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  /** Bytes per {@code gid_t} element on the pinned LP64 profiles. */
  static final int GID_BYTES = 4;

  private static volatile java.lang.invoke.MethodHandle getgroupsHandle;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle getgroupsOp() {
    java.lang.invoke.MethodHandle h = getgroupsHandle;
    if (h == null) {
      synchronized (PosixGroupsOps.class) {
        h = getgroupsHandle;
        if (h == null) {
          h = bind("getgroups",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS));
          getgroupsHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixGroupsOps.getgroups has no libc getgroups binding on this JVM");
    }
    return h;
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle bind(
      String symbol, java.lang.foreign.FunctionDescriptor desc) {
    PosixFdOps.requireNativeProfile();
    for (String candidate : PosixLibcLookup.candidates()) {
      java.lang.foreign.SymbolLookup lookup;
      try {
        lookup = java.lang.foreign.SymbolLookup.libraryLookup(
            candidate, java.lang.foreign.Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(symbol);
      if (found.isPresent()) {
        try {
          return java.lang.foreign.Linker.nativeLinker().downcallHandle(
              found.get(), desc,
              java.lang.foreign.Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  /**
   * {@code getgroups(size, list)}: with {@code size == 0} returns the
   * number of supplementary groups (the pinned sizing call, list
   * NULL); with a positive size the kernel writes up to {@code size}
   * group ids into the bounded writable span and returns their count.
   * Returns -1 with the captured errno published (EINVAL when empty)
   * on kernel failure; success preserves the errno cell. Any bad span
   * (negative size, non-null list at size zero's wrong profile,
   * closed/read-only/short/misaligned span for a positive size)
   * refuses loudly before any downcall.
   */
  @SuppressWarnings("restricted")
  public static int getgroups(int size, Addr list) {
    var listSlice = listSlice(size, list);
    var handle = getgroupsOp();
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) handle.invokeExact(state, size, listSlice);
      if (rc == -1) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1;
      }
      if (rc < 0 || (size > 0 && rc > size)) {
        // POSIX kernel contract: with a buffered call the success
        // count is in [0, size] (a short buffer is -1/EINVAL, never
        // a count above the caller's size). The size==0 sizing call
        // legitimately answers the full group count, above zero.
        DeviceErrno.set(DeviceErrno.EINVAL);
        return -1;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixGroupsOps.getgroups downcall failed: " + e, e);
    }
  }

  /** Zero-count NULL/slice, or the bounded writable gid span; refuses first. */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment listSlice(int size, Addr list) {
    if (size < 0) {
      throw new IllegalStateException(
          "REFUSED: getgroups size " + size + " is negative");
    }
    if (size == 0) {
      if (list == null || list == Addr.nullAddr()) {
        return java.lang.foreign.MemorySegment.NULL;
      }
      NativeSegment seg = nativeOpen(list, "list");
      long base = list.token;
      if (base < 0 || base > seg.byteSize()) {
        throw new IllegalStateException(
            "REFUSED: getgroups list span starts at " + base
                + " outside 0.." + seg.byteSize());
      }
      return seg.segment().asSlice(base, 0L);
    }
    long span = (long) size * GID_BYTES;
    NativeSegment seg = nativeOpen(list, "list");
    long base = list.token;
    long sizeBytes = seg.byteSize();
    if (base < 0 || base > sizeBytes || span > sizeBytes - base) {
      throw new IllegalStateException(
          "REFUSED: getgroups list span over [" + base + ",+" + span
              + ") outside 0.." + sizeBytes);
    }
    if ((base & (GID_BYTES - 1L)) != 0L) {
      throw new IllegalStateException(
          "REFUSED: getgroups list token " + base + " is not 4-byte aligned");
    }
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: getgroups list target is read-only; refusing output span ["
              + base + ",+" + span + ")");
    }
    list.refuseIfLiftedIntersect("getgroups list", base, span);
    return seg.segment().asSlice(base, span);
  }

  private static NativeSegment nativeOpen(Addr a, String what) {
    if (a == null) {
      throw new IllegalStateException("REFUSED: getgroups with null Addr (" + what + ")");
    }
    if (a.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: getgroups " + what + " needs a native Addr, have " + a.profile());
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: getgroups " + what + " owner closed or missing");
    }
    return seg;
  }
}
