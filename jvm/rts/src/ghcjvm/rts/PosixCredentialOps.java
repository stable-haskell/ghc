// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Exact FFM setter legs for the five pinned unix-2.8.8.0 credential
 * foreign ops {@code setuid}, {@code seteuid}, {@code setgid},
 * {@code setegid} and {@code setgroups} (all {@code ccall unsafe
 * static} in {@code System.Posix.User{,.ByteString}}; slot
 * credentials61). Pinned shapes: {@code CUid -> IO CInt},
 * {@code CGid -> IO CInt} (word32 id lane, int32 result) and
 * {@code CInt -> Ptr CGid -> IO CInt} for {@code setgroups}; the
 * pinned callers wrap every leg in {@code throwErrnoIfMinus1_}.
 *
 * <p>Note [Posix Credential Ops Narrow Family]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * This class owns only the setters. The read-only getters live in
 * {@link PosixIdentityOps} (whose narrow-family note scopes that
 * class) and the supplementary-group reader in
 * {@link PosixGroupsOps}; neither is changed here. Binding is lazy
 * and per symbol, and the explicit pinned native profile
 * ({@link #profile()}: darwin64/linux64 LP64 only) plus
 * {@link PosixFdOps#requireNativeAccess()} are required before any
 * binding attempt. Every downcall is bound through
 * {@link PosixLibcLookup#candidates()} (explicit {@code
 * libraryLookup} against the frozen candidates only, never {@code
 * defaultLookup}) with the errno capture state leading each call;
 * no arbitrary symbol is resolved. An unbound symbol refuses
 * loudly at its own leg; no leg fabricates a result.
 *
 * <p>Validation precedes binding and any downcall: an id outside
 * the unsigned word32 lane refuses with errno untouched (the
 * all-ones word32 value rides verbatim as the C {@code (uid_t)-1}
 * bit pattern, exactly like C; the kernel judges it). {@code
 * setgroups} takes the bounded input span discipline of {@link
 * PosixGroupsOps} mirrored for the read direction: a negative size
 * refuses; size zero accepts the guest {@code nullAddr#} (FFM null),
 * a Java null, or a live native span as a zero-length slice; a
 * positive size needs a live native span of {@code size * 4} bytes
 * at a 4-byte-aligned token with no lifted-cell intersection (the
 * kernel only reads it, so a read-only span is admissible). On
 * {@code -1} the captured errno is published to {@link DeviceErrno}
 * (EINVAL when the capture is empty; EINTR on a Java interrupt,
 * flag restored); success preserves the errno cell.
 */
public final class PosixCredentialOps {
  private PosixCredentialOps() {}

  /** The pinned profile names returned by {@link #profileFor}. */
  static final String DARWIN64 = "darwin64";
  static final String LINUX64 = "linux64";

  /**
   * The pinned LP64 profile for an explicit {@code os.name}/
   * {@code os.arch} probe: {@code darwin64} on Darwin, {@code linux64}
   * on Linux, refusal elsewhere (including null probes and non-LP64
   * arches). Package seam for hermetic checks.
   */
  static String profileFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: PosixCredentialOps has no pinned profile for null os/arch");
    }
    String lower = os.toLowerCase(java.util.Locale.ROOT);
    boolean lp64 = arch.equals("aarch64") || arch.equals("arm64")
        || arch.equals("x86_64") || arch.equals("amd64");
    if ((lower.contains("mac") || lower.contains("darwin")) && lp64) {
      return DARWIN64;
    }
    if (lower.contains("linux") && lp64) {
      return LINUX64;
    }
    throw new IllegalStateException(
        "REFUSED: PosixCredentialOps has no pinned LP64 profile for os.name="
            + os + " os.arch=" + arch);
  }

  /** The pinned profile for this JVM; refuses loudly elsewhere. */
  static String profile() {
    return profileFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  /** Bytes per {@code gid_t} element on the pinned LP64 profiles. */
  static final int GID_BYTES = 4;

  private static final int ID_SETUID = 0;
  private static final int ID_SETEUID = 1;
  private static final int ID_SETGID = 2;
  private static final int ID_SETEGID = 3;
  private static final int ID_SETGROUPS = 4;

  /** First candidate providing each family symbol wins; handles built once, lazily. */
  private static volatile java.lang.invoke.MethodHandle[] credentialHandles;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle[] credentialHandles() {
    if (!PosixFdOps.isNativeProfile()) {
      throw new IllegalStateException("REFUSED: process credentials require the native profile");
    }
    java.lang.invoke.MethodHandle[] h = credentialHandles;
    if (h != null) {
      return h;
    }
    synchronized (PosixCredentialOps.class) {
      h = credentialHandles;
      if (h != null) {
        return h;
      }
      profile();
      PosixFdOps.requireNativeAccess();
      String[] logical = {"setuid", "seteuid", "setgid", "setegid", "setgroups"};
      java.lang.foreign.FunctionDescriptor idDesc = java.lang.foreign.FunctionDescriptor.of(
          java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT);
      java.lang.foreign.FunctionDescriptor[] descs = {
        idDesc, idDesc, idDesc, idDesc,
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.ADDRESS),
      };
      java.lang.foreign.Linker.Option capture =
          java.lang.foreign.Linker.Option.captureCallState("errno");
      h = new java.lang.invoke.MethodHandle[logical.length];
      for (int i = 0; i < logical.length; i++) {
        for (String candidate : PosixLibcLookup.candidates()) {
          java.lang.foreign.SymbolLookup lookup;
          try {
            lookup = java.lang.foreign.SymbolLookup.libraryLookup(
                candidate, java.lang.foreign.Arena.global());
          } catch (RuntimeException e) {
            continue;
          }
          var found = lookup.find(logical[i]);
          if (found.isPresent()) {
            try {
              h[i] = java.lang.foreign.Linker.nativeLinker().downcallHandle(
                  found.get(), descs[i], capture);
            } catch (RuntimeException e) {
              h[i] = null;
            }
            break;
          }
        }
      }
      credentialHandles = h;
      return h;
    }
  }

  private static java.lang.invoke.MethodHandle credentialOp(int index, String facade) {
    java.lang.invoke.MethodHandle h = credentialHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixCredentialOps." + facade + " has no libc " + facade
              + " binding on this JVM");
    }
    return h;
  }

  /** True when every family symbol is bound on this JVM. */
  public static boolean allBound() {
    for (java.lang.invoke.MethodHandle handle : credentialHandles()) {
      if (handle == null) {
        return false;
      }
    }
    return true;
  }

  /**
   * A uid/gid rides the long lane zero-extended from its word32
   * physical rep; values outside the unsigned 32-bit lane refuse
   * before binding or any downcall. The all-ones word32 value (C
   * {@code (uid_t)-1}) passes verbatim as its int32 bit pattern.
   * Package seam for hermetic assertion (no syscall needed).
   */
  static int checkedId(long id, String facade, String lane) {
    if (id < 0L || id > 0xFFFF_FFFFL) {
      throw new IllegalStateException(
          "REFUSED: PosixCredentialOps." + facade + " " + lane + " " + id
              + " outside the word32 lane");
    }
    return (int) id;
  }

  /** The {@code -1} errno distinction shared by all five legs (see the Note). */
  private static int checkedResult(int rc, java.lang.foreign.MemorySegment state) {
    if (rc == -1) {
      int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
      DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
      return -1;
    }
    return rc;
  }

  private static int invokeId(int index, long id, String facade, String lane) {
    int iid = checkedId(id, facade, lane);
    java.lang.invoke.MethodHandle h = credentialOp(index, facade);
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) h.invokeExact(state, iid);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixCredentialOps." + facade + " downcall failed: " + e, e);
    }
  }

  /** {@code int setuid(uid_t uid)}: sets real/effective/saved uid; kernel judges. */
  public static int setuid(long uid) {
    return invokeId(ID_SETUID, uid, "setuid", "uid");
  }

  /** {@code int seteuid(uid_t euid)}: sets only the effective uid; kernel judges. */
  public static int seteuid(long euid) {
    return invokeId(ID_SETEUID, euid, "seteuid", "euid");
  }

  /** {@code int setgid(gid_t gid)}: sets real/effective/saved gid; kernel judges. */
  public static int setgid(long gid) {
    return invokeId(ID_SETGID, gid, "setgid", "gid");
  }

  /** {@code int setegid(gid_t egid)}: sets only the effective gid; kernel judges. */
  public static int setegid(long egid) {
    return invokeId(ID_SETEGID, egid, "setegid", "egid");
  }

  /**
   * {@code int setgroups(int size, const gid_t* list)}: replaces the
   * supplementary group set with the {@code size} ids in the bounded
   * native span (NULL/zero-length at size zero, like the pinned
   * {@code withArrayLen []} call). Bad spans refuse before binding
   * or any downcall (see the Note).
   */
  @SuppressWarnings("restricted")
  public static int setgroups(int size, Addr list) {
    var listSlice = groupsSlice(size, list);
    java.lang.invoke.MethodHandle h = credentialOp(ID_SETGROUPS, "setgroups");
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) h.invokeExact(state, size, listSlice);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixCredentialOps.setgroups downcall failed: " + e, e);
    }
  }

  /** Zero-count NULL/slice, or the bounded gid input span; refuses first. */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment groupsSlice(int size, Addr list) {
    if (size < 0) {
      throw new IllegalStateException(
          "REFUSED: setgroups size " + size + " is negative");
    }
    if (size == 0) {
      if (list == null || list == Addr.nullAddr()) {
        return java.lang.foreign.MemorySegment.NULL;
      }
      NativeSegment seg = nativeOpen(list, "list");
      long base = list.token;
      if (base < 0 || base > seg.byteSize()) {
        throw new IllegalStateException(
            "REFUSED: setgroups list span starts at " + base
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
          "REFUSED: setgroups list span over [" + base + ",+" + span
              + ") outside 0.." + sizeBytes);
    }
    if ((base & (GID_BYTES - 1L)) != 0L) {
      throw new IllegalStateException(
          "REFUSED: setgroups list token " + base + " is not 4-byte aligned");
    }
    list.refuseIfLiftedIntersect("setgroups list", base, span);
    return seg.segment().asSlice(base, span);
  }

  private static NativeSegment nativeOpen(Addr a, String what) {
    if (a == null) {
      throw new IllegalStateException("REFUSED: setgroups with null Addr (" + what + ")");
    }
    if (a.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: setgroups " + what + " needs a native Addr, have " + a.profile());
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: setgroups " + what + " owner closed or missing");
    }
    return seg;
  }
}
