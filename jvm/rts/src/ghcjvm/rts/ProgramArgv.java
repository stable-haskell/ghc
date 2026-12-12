// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * Captured program argv for the Goal 0028 packaging seam: the explicit holder
 * behind {@code getProgArgv} / {@code getFullProgArgv}.
 *
 * <p>Pinned C shape (pinned GHC rev {@code 2c2ebfa8}, {@code rts/RtsFlags.c}):
 * {@code void getProgArgv(int *argc, char **argv[])} (lines 2643-2647: {@code
 * if (argc) { *argc = prog_argc; } if (argv) { *argv = prog_argv; }}) and
 * {@code void getFullProgArgv(int *argc, char **argv[])} (lines 2681-2685:
 * the same two guarded stores from {@code full_prog_argc} / {@code
 * full_prog_argv}). Both value globals are C {@code int} (lines 47, 49).
 * The Goal 0028 frozen contract lowers both to JSTG {@code
 * [addr,addr,VOID]->[]} as {@code ccall UNSAFE void(int*,char***)}.
 *
 * <p>Capture boundary. {@link #capture} takes its inputs pre-separated: {@code
 * argv0} is the program artifact path (the truthful target-defined Java-launch
 * choice for the native {@code argv[0]} slot) and {@code programArgs} carries
 * program arguments only. The launcher passes program args only: {@code java},
 * {@code -jar}, JVM flags, and entry selectors are excluded upstream, never
 * filtered here. {@code argc} includes {@code argv0} ({@code argc = 1 +
 * programArgs.size()}), matching the native count.
 *
 * <p>First-slice identity. Ordinary and full argv are IDENTICAL in this slice:
 * both FFI labels share the single fill entry {@link #fillArgv}, and no GHC
 * RTS-option parsing is claimed anywhere. The {@code setProgArgv} setter
 * ({@link #setProgArgv}, the {@code withArgs} leg) decodes the guest
 * {@code char**} table into a fresh virtual holder installed as
 * {@link #virtualArgv()}; {@code withArgs} / {@code withProgName} machinery
 * itself (restore-on-exit, Haskell-side list handling) stays guest code.
 *
 * <p>Encoding (explicit supported profile). Every arg is a valid Java string
 * carried as UTF-8 bytes plus one NUL terminator. Capture rejects loudly
 * (named {@code REFUSED} diagnostics): embedded NUL, unpaired surrogates,
 * and null inputs. The empty string is legal (zero-length payload plus NUL).
 * The original arbitrary POSIX byte argv is unavailable on this target: Java
 * strings are the only input, and no locale decoding is performed here.
 *
 * <p>Native layout. One closable {@link NativeSegment} per arg holds the
 * NUL-terminated bytes, plus one native {@code char**} table of {@code
 * (argc+1)*8} bytes whose entries point at the arg segments and whose last
 * slot is NULL. Table entries are installed with the owner-preserving typed
 * store, so {@link Addr#readAddrOff} resolves them. The table is explicitly
 * zero-filled before the entries install, so the NULL end holds
 * independently of allocator zeroing.
 *
 * <p>Fill order and NULL. {@link #fillArgv} writes the CInt {@code argc} as
 * 32-bit FIRST, then the typed table pointer via {@link
 * NativePointerStoreOps#writeAddrOffAt} (which preserves the table owner on
 * the caller's cell). Either output may independently be C NULL: a Java
 * {@code null} or a null-token {@code Addr} (PURE token 0, {@link
 * Addr#nullAddr()}) each mean NULL and skip that store, exactly like the
 * native guarded stores. Both cells are fully validated before either write
 * runs, so a bad cell faults with no partial effect.
 *
 * <p>Ownership and lifetime. The holder owns the table and every arg segment;
 * {@link #close} releases them all. Any use after close (including {@link
 * #argc} and {@link #fillArgv}) refuses loudly. The integrator retains the
 * holder from launcher capture through flush, finalizers, and teardown: it
 * is never closed mid-run. Capture is single-shot at startup; fill and close
 * serialize on the holder.
 *
 * <p>Failure mode. {@link #fillArgv} returns {@link Abi#RETURN} with all
 * stale reference lanes cleared (the void-result convention) or records a
 * loud named fault ({@code REFUSED: getProgArgv ...}) and returns {@link
 * Abi#FAULT}. Only a null fiber throws (there is no fault carrier), and
 * capture-time validation throws (there is no fiber yet either).
 *
 * <p>The holder is EXPLICIT: callers pass it to {@link #fillArgv}. The one
 * narrow exception is {@link #fillArgvForFiber}, the production-lowering
 * wrapper, which reads {@code f.scheduler.programArgv} itself (a null
 * scheduler yields a null holder, which {@link #fillArgv} FAULTs rather
 * than dereferencing).
 */
public final class ProgramArgv implements AutoCloseable {
  /** Hard cap on {@code setProgArgv} argc (fail closed above it). */
  static final int MAX_ARGC = 4096;

  /** Hard cap on total decoded argv bytes in one {@code setProgArgv}. */
  static final int MAX_ARGV_BYTES = 4 << 20;

  /** Virtual holder installed by {@link #setProgArgv}; guarded by class lock. */
  private static ProgramArgv VIRTUAL;

  private final NativeSegment table;
  private final List<NativeSegment> args;
  private final int argc;
  private boolean closed;

  private ProgramArgv(NativeSegment table, List<NativeSegment> args, int argc) {
    this.table = table;
    this.args = args;
    this.argc = argc;
  }

  /**
   * Captures {@code argv0} plus the pre-separated program args into owned
   * native storage.
   *
   * @param argv0 the program artifact path for the native {@code argv[0]}
   *     slot; null, embedded NUL, and unpaired surrogates are refused
   * @param programArgs program arguments only (no JVM/launcher tokens);
   *     a null list or a null element is refused
   * @return the explicit holder; {@link #argc} is {@code 1 +
   *     programArgs.size()}
   * @throws IllegalStateException with a named {@code REFUSED} diagnostic
   *     on any validation failure
   */
  public static ProgramArgv capture(String argv0, List<String> programArgs) {
    if (argv0 == null) {
      throw new IllegalStateException("REFUSED: ProgramArgv.capture with null argv0");
    }
    if (programArgs == null) {
      throw new IllegalStateException("REFUSED: ProgramArgv.capture with null programArgs");
    }
    List<String> snap = new ArrayList<>(programArgs.size() + 1);
    snap.add(argv0);
    int index = 0;
    for (String arg : programArgs) {
      index++;
      if (arg == null) {
        throw new IllegalStateException(
            "REFUSED: ProgramArgv.capture with null program arg at index " + index);
      }
      snap.add(arg);
    }
    List<byte[]> cstrs = new ArrayList<>(snap.size());
    for (int k = 0; k < snap.size(); k++) {
      cstrs.add(encodeCString(snap.get(k), k));
    }
    List<NativeSegment> segs = new ArrayList<>(cstrs.size());
    boolean done = false;
    try {
      for (byte[] cstr : cstrs) {
        // Closable per-arg storage: the read-only snapshot factories use an
        // automatic lifetime whose close refuses, which cannot satisfy the
        // holder-owned close() contract, so each arg gets its own segment.
        NativeSegment seg = new NativeSegment(cstr.length);
        seg.segment().asSlice(0, cstr.length).copyFrom(MemorySegment.ofArray(cstr));
        segs.add(seg);
      }
      long tableBytes;
      try {
        tableBytes = Math.multiplyExact((long) segs.size() + 1L, 8L);
      } catch (ArithmeticException e) {
        throw new IllegalStateException(
            "REFUSED: ProgramArgv.capture argv table size overflow for argc " + segs.size());
      }
      NativeSegment table = new NativeSegment(tableBytes);
      boolean tableDone = false;
      try {
        table.fill(0, tableBytes, (byte) 0);
        Addr tableAddr = table.addr(0);
        for (int k = 0; k < segs.size(); k++) {
          long at;
          try {
            at = Math.multiplyExact((long) k, 8L);
          } catch (ArithmeticException e) {
            throw new IllegalStateException(
                "REFUSED: ProgramArgv.capture table offset overflow at index " + k);
          }
          NativePointerStoreOps.writeAddrOffAt(tableAddr, at, segs.get(k).addr(0));
        }
        tableDone = true;
      } finally {
        if (!tableDone) {
          table.close();
        }
      }
      ProgramArgv holder = new ProgramArgv(table, List.copyOf(segs), segs.size());
      done = true;
      return holder;
    } finally {
      if (!done) {
        for (NativeSegment seg : segs) {
          try {
            seg.close();
          } catch (RuntimeException | Error ignored) {
            // Best-effort release on the failure path; the original
            // failure propagates.
          }
        }
      }
    }
  }

  /**
   * The captured count, INCLUDING {@code argv0} ({@code 1 +
   * programArgs.size()}).
   *
   * @throws IllegalStateException on use after {@link #close}
   */
  public synchronized int argc() {
    if (closed) {
      throw new IllegalStateException("REFUSED: ProgramArgv.argc on a closed holder");
    }
    return argc;
  }

  /**
   * Serves one {@code getProgArgv} / {@code getFullProgArgv} call (the two
   * labels share this single entry in the first ordinary-args-only slice).
   * Writes the 32-bit {@code argc} FIRST, then the typed table pointer;
   * either output independently NULL (Java {@code null} or null-token {@code
   * Addr}) skips that store. Both cells validate before either write, so a
   * bad cell faults with no partial effect.
   *
   * @param f the calling fiber; cleared reference lanes and the fault
   *     carrier on failure
   * @param argcOut the {@code int*} cell, or C NULL (Java {@code null} or
   *     null-token {@code Addr})
   * @param argvOut the {@code char***} cell, or C NULL likewise
   * @param h the explicit holder; null or closed faults
   * @return {@link Abi#RETURN} with stale reference lanes cleared, or
   *     {@link Abi#FAULT} with a named {@code REFUSED: getProgArgv ...}
   *     fault recorded
   * @throws IllegalStateException with a named {@code REFUSED} diagnostic
   *     when the fiber itself is null (no fault carrier exists)
   */
  public static int fillArgv(Fiber f, Object argcOut, Object argvOut, ProgramArgv h) {
    if (f == null) {
      throw new IllegalStateException("REFUSED: getProgArgv with null fiber");
    }
    if (h == null) {
      return f.fault("REFUSED: getProgArgv with null ProgramArgv holder");
    }
    synchronized (h) {
      if (h.closed) {
        return f.fault("REFUSED: getProgArgv on a closed ProgramArgv holder");
      }
      final Addr argcCell;
      final Addr argvCell;
      try {
        argcCell = requireOutCell(argcOut, 4, "argc");
        argvCell = requireOutCell(argvOut, 8, "argv");
      } catch (IllegalStateException | IndexOutOfBoundsException e) {
        return f.fault(e.getMessage());
      }
      // Both cells validated above; these writes cannot fail on a live
      // holder. argc FIRST, then the owner-preserving table pointer.
      if (argcCell != null) {
        argcCell.writeInt32OffAt(0, h.argc);
      }
      if (argvCell != null) {
        NativePointerStoreOps.writeAddrOffAt(argvCell, 0, h.table.addr(0));
      }
      for (int i = 0; i < f.r.length; i++) {
        f.r[i] = null;
      }
      return Abi.RETURN;
    }
  }

  /**
   * Narrow scheduler-holder wrapper over {@link #fillArgv} for lowered
   * {@code getProgArgv} call sites: the holder is the running fiber's
   * scheduler-retained {@code programArgv} (null when uncaptured). A null
   * scheduler yields a null holder, so the call FAULTs through
   * {@link #fillArgv} instead of dereferencing a missing scheduler; a null
   * fiber still throws (no fault carrier exists), exactly as
   * {@link #fillArgv}.
   *
   * @param f the calling fiber
   * @param argcOut the {@code int*} cell, or C NULL likewise
   * @param argvOut the {@code char***} cell, or C NULL likewise
   * @return {@link Abi#RETURN} or {@link Abi#FAULT}, as {@link #fillArgv}
   */
  public static int fillArgvForFiber(Fiber f, Object argcOut, Object argvOut) {
    if (f == null) {
      throw new IllegalStateException("REFUSED: getProgArgv with null fiber");
    }
    Scheduler s = f.scheduler;
    return fillArgv(f, argcOut, argvOut, s == null ? null : s.programArgv);
  }

  /**
   * Serves the pinned {@code setProgArgv(int argc, char *argv[])} setter
   * (the {@code withArgs} leg): decodes {@code argc} guest C strings from
   * the {@code char**} table, captures them into a fresh holder, and
   * installs it as the virtual argv (see {@link #virtualArgv()}), closing
   * the superseded virtual holder. Guest strings are copied, so later
   * guest mutation of the table cannot corrupt the installed argv.
   * {@code argc == 0} with any table installs the empty argv
   * ({@code argv0 == ""}, no program args).
   *
   * @param argcLane the CInt argc on the long lane; must fit signed
   *     32-bit and lie in {@code [0, MAX_ARGC]}
   * @param argv the {@code char**} table as a NATIVE {@link Addr}
   *     (required non-null when {@code argc > 0})
   * @throws IllegalStateException with a named {@code REFUSED}
   *     diagnostic on any shape, cap, null-entry, or decode failure;
   *     the previously installed virtual argv is left untouched
   */
  public static void setProgArgv(long argcLane, Object argv) {
    if (argcLane != (int) argcLane) {
      throw new IllegalStateException(
          "REFUSED: setProgArgv argc " + argcLane + " outside the int32 lane");
    }
    int argc = (int) argcLane;
    if (argc < 0 || argc > MAX_ARGC) {
      throw new IllegalStateException(
          "REFUSED: setProgArgv argc " + argc + " outside [0," + MAX_ARGC + "]");
    }
    List<String> decoded = new ArrayList<>(argc);
    if (argc > 0) {
      if (!(argv instanceof Addr table)) {
        throw new IllegalStateException(
            "REFUSED: setProgArgv argv table must be an Addr, got "
                + (argv == null ? "Java null" : argv.getClass().getName()));
      }
      long total = 0;
      for (int i = 0; i < argc; i++) {
        Addr entry;
        try {
          entry = table.readAddrOff(i);
        } catch (RuntimeException e) {
          throw new IllegalStateException(
              "REFUSED: setProgArgv argv entry " + i + " unreadable: " + e.getMessage(), e);
        }
        if (entry == null || entry.profile() == Addr.Profile.PURE && entry.token == 0L) {
          throw new IllegalStateException(
              "REFUSED: setProgArgv argv entry " + i + " is null");
        }
        String s;
        try {
          s = CStringOps.decodeCString(entry);
        } catch (RuntimeException e) {
          throw new IllegalStateException(
              "REFUSED: setProgArgv argv entry " + i + " undecodable: " + e.getMessage(), e);
        }
        total += s.getBytes(StandardCharsets.UTF_8).length + 1L;
        if (total > MAX_ARGV_BYTES) {
          throw new IllegalStateException("REFUSED: setProgArgv argv over byte cap");
        }
        decoded.add(s);
      }
    }
    String argv0 = decoded.isEmpty() ? "" : decoded.get(0);
    List<String> rest = decoded.size() <= 1 ? List.of() : List.copyOf(decoded.subList(1, decoded.size()));
    ProgramArgv fresh = capture(argv0, rest);
    ProgramArgv old;
    synchronized (ProgramArgv.class) {
      old = VIRTUAL;
      VIRTUAL = fresh;
    }
    if (old != null) {
      old.close();
    }
  }

  /**
   * The virtual argv most recently installed by {@link #setProgArgv}, or
   * {@code null} when none was installed (or after
   * {@link #clearVirtualArgvForTests()}). The returned holder belongs to
   * the virtual slot: a later {@code setProgArgv} closes it, so callers
   * must use it promptly or retain their own {@link #capture}.
   */
  public static ProgramArgv virtualArgv() {
    synchronized (ProgramArgv.class) {
      return VIRTUAL;
    }
  }

  /** Test hook: closes and clears the virtual argv slot. */
  public static void clearVirtualArgvForTests() {
    ProgramArgv old;
    synchronized (ProgramArgv.class) {
      old = VIRTUAL;
      VIRTUAL = null;
    }
    if (old != null) {
      old.close();
    }
  }

  /**
   * Releases the table and every arg segment. Idempotent: a second close is
   * a silent no-op. The integrator never closes mid-run (the holder is
   * retained through flush, finalizers, and teardown).
   */
  @Override
  public synchronized void close() {
    if (closed) {
      return;
    }
    closed = true;
    try {
      table.close();
    } finally {
      for (NativeSegment seg : args) {
        seg.close();
      }
    }
  }

  /**
   * Validates one output cell: Java {@code null} and null-token {@code Addr}
   * (PURE token 0) mean C NULL and return null; otherwise a NATIVE {@code
   * Addr} with a live owner, a full {@code width}-byte in-span cell at its
   * token, writable storage, and no lifted-cell intersection is required.
   */
  private static Addr requireOutCell(Object out, int width, String which) {
    if (out == null) {
      return null;
    }
    if (!(out instanceof Addr a)) {
      throw failNotAddr(out, which);
    }
    if (a.profile() == Addr.Profile.PURE && a.token == 0L) {
      return null;
    }
    if (a.profile() != Addr.Profile.NATIVE) {
      throw failNotNative(a, which);
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw failClosedOwner(which);
    }
    long size = seg.byteSize();
    if (a.token < 0 || a.token > size || size - a.token < width) {
      throw failOutOfSpan(a, size, width, which);
    }
    if (seg.segment().isReadOnly()) {
      throw failReadOnly(which);
    }
    refuseLifted(a, width, which);
    return a;
  }

  /** Cold non-Addr refusal (byte-identical diagnostic). */
  private static IllegalStateException failNotAddr(Object out, String which) {
    return new IllegalStateException("REFUSED: getProgArgv " + which + " cell is a "
        + out.getClass().getName() + " (a NATIVE Addr, null, or nullAddr# is required)");
  }

  /** Cold non-native-profile refusal (byte-identical diagnostic). */
  private static IllegalStateException failNotNative(Addr a, String which) {
    return new IllegalStateException("REFUSED: getProgArgv " + which + " cell is a "
        + a.profile() + " Addr (a NATIVE Addr, null, or nullAddr# is required)");
  }

  /** Cold closed-or-missing-owner refusal (byte-identical diagnostic). */
  private static IllegalStateException failClosedOwner(String which) {
    return new IllegalStateException(
        "REFUSED: getProgArgv " + which + " cell owner is closed or missing");
  }

  /** Cold out-of-span refusal (byte-identical diagnostic). */
  private static IndexOutOfBoundsException failOutOfSpan(Addr a, long size, int width, String which) {
    return new IndexOutOfBoundsException("REFUSED: getProgArgv " + which
        + " cell out of span: " + a.token + " over " + size + " needs " + width);
  }

  /** Cold read-only-storage refusal (byte-identical diagnostic). */
  private static IllegalStateException failReadOnly(String which) {
    return new IllegalStateException(
        "REFUSED: getProgArgv " + which + " cell is on read-only storage");
  }

  /** Cold lifted-intersection probe (byte-identical context string). */
  private static void refuseLifted(Addr a, int width, String which) {
    a.refuseIfLiftedIntersect("getProgArgv " + which, a.token, width);
  }

  /**
   * Encodes one arg as UTF-8 bytes plus a single NUL terminator. Embedded
   * NUL and unpaired surrogates are refused loudly (named by slot); the
   * empty string is legal. Differs from the shared InfoProv encoder
   * deliberately: NUL must refuse here rather than truncate.
   */
  private static byte[] encodeCString(String value, int index) {
    String what = index == 0 ? "argv0" : "program arg at index " + index;
    for (int i = 0; i < value.length(); i++) {
      char c = value.charAt(i);
      if (c == 0) {
        throw new IllegalStateException(
            "REFUSED: ProgramArgv.capture embedded NUL in " + what);
      }
      if (Character.isHighSurrogate(c)) {
        if (i + 1 >= value.length() || !Character.isLowSurrogate(value.charAt(i + 1))) {
          throw new IllegalStateException(
              "REFUSED: ProgramArgv.capture unpaired high surrogate in " + what + " at char " + i);
        }
        i++;
      } else if (Character.isLowSurrogate(c)) {
        throw new IllegalStateException(
            "REFUSED: ProgramArgv.capture unpaired low surrogate in " + what + " at char " + i);
      }
    }
    byte[] utf8 = value.getBytes(StandardCharsets.UTF_8);
    byte[] out = new byte[utf8.length + 1];
    System.arraycopy(utf8, 0, out, 0, utf8.length);
    out[utf8.length] = 0;
    return out;
  }
}
