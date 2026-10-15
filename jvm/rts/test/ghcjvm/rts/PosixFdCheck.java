// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * FFI-A POSIX fd direct checks (Goal 0024): {@link PosixFdOps},
 * {@link PosixFdTable}, and the existing-helper pins for the fd rows
 * (bound-threads, get-errno, fdReady write-poll, isatty-invalid,
 * locale-encoding bytes).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.PosixFdCheck}. Exits nonzero on any failure.
 * The check never closes stdio fds 0/1/2 and never writes to them except
 * through this file's own {@code System.out} progress lines. All owned
 * fds (test pipes, temp files, dup aliases) are closed before return.
 *
 * <p>TEST-ONLY SCAFFOLD: this file binds its own {@code pipe}/{@code open}/
 * {@code write} downcalls from the same frozen libc candidates purely to
 * manufacture owned fds and test data. Those three symbols are not lane
 * helpers, take no part in admission, and must not be mistaken for
 * covered rows.
 */
public final class PosixFdCheck {
  private PosixFdCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void expectRefused(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "expected REFUSED, returned normally");
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().startsWith("REFUSED"),
          "wrong refusal: " + e.getMessage());
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  /**
   * Runs {@code r} for a refusal row that also asserts errno/bytes
   * preservation: the REFUSED message, or a {@code "WRONG ..."}
   * diagnostic when the shape is off (null when it returned normally).
   */
  private static String refusedMessage(Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      return msg != null && msg.startsWith("REFUSED") ? msg : "WRONG REFUSAL: " + msg;
    } catch (Throwable t) {
      return "WRONG THROWABLE: " + t;
    }
    return null;
  }

  /**
   * Strict refusal oracle: a valid refusal starts with {@code REFUSED}
   * AND carries the expected discriminant. A {@code "WRONG ..."}
   * diagnostic (or null) never passes, even when it happens to contain
   * the discriminant substring.
   */
  private static boolean isRefused(String msg, String discriminant) {
    return msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant);
  }

  private static StableTable.StablePtr mkCarrier(Object payload) {
    return StableTable.RUNTIME.mkPtr(payload);
  }

  private static void freeCarrier(StableTable.StablePtr carrier) {
    StableTable.RUNTIME.free(carrier.id);
  }

  // ------------------------------------------------------------------
  // Test-only scaffold: pipe/open/write downcalls (NOT lane helpers).
  // ------------------------------------------------------------------

  private static MethodHandle pipeHandle;
  private static MethodHandle openHandle;
  private static MethodHandle writeHandle;
  private static MemoryLayout errnoLayout;
  private static String scaffoldLibrary;

  @SuppressWarnings("restricted")
  private static void bindScaffold() {
    Linker linker = Linker.nativeLinker();
    errnoLayout = Linker.Option.captureStateLayout();
    RuntimeException last = null;
    for (String candidate : PosixFdOps.LIBRARY_CANDIDATES) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        last = e;
        continue;
      }
      var pipe = lookup.find("pipe");
      var open = lookup.find("open");
      var write = lookup.find("write");
      if (pipe.isEmpty() || open.isEmpty() || write.isEmpty()) {
        continue;
      }
      try {
        pipeHandle =
            linker.downcallHandle(
                pipe.get(),
                FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS),
                Linker.Option.captureCallState("errno"));
        openHandle =
            linker.downcallHandle(
                open.get(),
                FunctionDescriptor.of(
                    ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT),
                Linker.Option.captureCallState("errno"));
        writeHandle =
            linker.downcallHandle(
                write.get(),
                FunctionDescriptor.of(
                    ValueLayout.JAVA_LONG,
                    ValueLayout.JAVA_INT,
                    ValueLayout.ADDRESS,
                    ValueLayout.JAVA_LONG),
                Linker.Option.captureCallState("errno"));
        scaffoldLibrary = candidate;
        return;
      } catch (RuntimeException e) {
        last = e;
      }
    }
    throw new IllegalStateException("PosixFdCheck scaffold bind failed: " + last, last);
  }

  /** Test-only {@code pipe(2)}: returns {readFd, writeFd}. */
  private static int[] pipe() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      MemorySegment fds = arena.allocate(ValueLayout.JAVA_INT, 2);
      int rc = (int) pipeHandle.invokeExact(state, fds);
      if (rc != 0) {
        throw new IllegalStateException(
            "scaffold pipe failed: " + state.get(ValueLayout.JAVA_INT, 0));
      }
      return new int[] {
        fds.get(ValueLayout.JAVA_INT, 0), fds.get(ValueLayout.JAVA_INT, 4),
      };
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("scaffold pipe downcall failed", t);
    }
  }

  /** Test-only {@code open(path, flags)} ({@code O_RDONLY=0}, {@code O_RDWR=2} both platforms). */
  private static int scaffoldOpen(String path, int flags) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      MemorySegment cpath = arena.allocateFrom(path, StandardCharsets.UTF_8);
      int rc = (int) openHandle.invokeExact(state, cpath, flags);
      if (rc < 0) {
        throw new IllegalStateException(
            "scaffold open failed: " + state.get(ValueLayout.JAVA_INT, 0));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("scaffold open downcall failed", t);
    }
  }

  /** Test-only {@code write(2)} of {@code bytes} (full write or throw). */
  private static void scaffoldWrite(int fd, byte[] bytes) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      MemorySegment buf =
          bytes.length == 0
              ? arena.allocate(1).asSlice(0, 0)
              : arena.allocateFrom(ValueLayout.JAVA_BYTE, bytes);
      long rc = (long) writeHandle.invokeExact(state, fd, buf, (long) bytes.length);
      if (rc != bytes.length) {
        throw new IllegalStateException(
            "scaffold write short: " + rc + " errno " + state.get(ValueLayout.JAVA_INT, 0));
      }
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("scaffold write downcall failed", t);
    }
  }

  private static byte[] readBytes(NativeSegment seg, long at, int len) {
    byte[] out = new byte[len];
    for (int i = 0; i < len; i++) {
      out[i] = seg.getByte(at + i);
    }
    return out;
  }

  // ------------------------------------------------------------------
  // Tests.
  // ------------------------------------------------------------------

  private static void profileGate() {
    NativeSegment seg = new NativeSegment(8);
    try {
      expectRefused("profile.read-refuses-unbound",
          () -> PosixFdOps.read(0L, Addr.nativeAddr(seg, 0), 1L));
      expectRefused("profile.close-refuses-unbound", () -> PosixFdOps.close(3L));
      PosixFdOps.selectNativeProfile();
      PosixFdOps.selectNativeProfile();
      check("profile.selected", PosixFdOps.isNativeProfile(), "not selected");
      System.out.println("info libc=" + PosixFdOps.boundLibrary());
      bindScaffold();
      System.out.println("info scaffold=" + scaffoldLibrary);
    } finally {
      seg.close();
    }
  }

  private static void existingHelperPins() {
    check("pin.boundThreads", DeviceThreads.boundThreads(), "expected true");
    byte[] enc = DeviceLocale.encodingBytes();
    check(
        "pin.localeEncoding",
        enc.length == 6
            && enc[0] == 'U'
            && enc[1] == 'T'
            && enc[2] == 'F'
            && enc[3] == '-'
            && enc[4] == '8'
            && enc[5] == 0,
        "expected UTF-8 NUL");
    // fdReady write-poll of fd 1 answers 1, errno preserved.
    PosixFdOps.close(-1L);
    check("pin.errno-primed", DeviceErrno.get() == DeviceErrno.EBADF, "errno not EBADF");
    long ready = DevicePoll.ready(1L, 1L, 0L, 0L);
    check("pin.fdReady-write-poll", ready == 1L, "rc=" + ready);
    check("pin.fdReady-preserves", DeviceErrno.get() == DeviceErrno.EBADF, "errno clobbered");
    // isatty on a non-stdio fd answers 0/EBADF deterministically.
    long tty = DeviceTty.isatty(99L);
    check("pin.isatty-invalid", tty == 0L && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + tty + " errno=" + DeviceErrno.get());
  }

  private static void readPipeRoundtrip() {
    int[] fds = pipe();
    NativeSegment seg = new NativeSegment(32);
    try {
      byte[] msg = "hello-fd".getBytes(StandardCharsets.UTF_8);
      scaffoldWrite(fds[1], msg);
      long rc = PosixFdOps.read(fds[0], Addr.nativeAddr(seg, 4), msg.length);
      check("read.pipe-roundtrip", rc == msg.length, "rc=" + rc);
      byte[] got = readBytes(seg, 4, msg.length);
      check("read.pipe-bytes", java.util.Arrays.equals(got, msg), "mismatch");
      // Zero-count read returns 0, errno preserved (still EBADF from pins).
      long z = PosixFdOps.read(fds[0], Addr.nativeAddr(seg, 0), 0L);
      check("read.zero-count", z == 0L, "rc=" + z);
      check("read.zero-preserves", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
    } finally {
      PosixFdOps.close(fds[0]);
      PosixFdOps.close(fds[1]);
      seg.close();
    }
  }

  private static void writePipeRoundtrip() {
    int[] fds = pipe();
    NativeSegment seg = new NativeSegment(32);
    try {
      byte[] msg = "hello-write".getBytes(StandardCharsets.UTF_8);
      for (int i = 0; i < msg.length; i++) {
        seg.setByte(4 + i, msg[i]);
      }
      long w = PosixFdOps.write(fds[1], Addr.nativeAddr(seg, 4), msg.length);
      check("write.pipe-roundtrip", w == msg.length, "rc=" + w);
      long r = PosixFdOps.read(fds[0], Addr.nativeAddr(seg, 16), msg.length);
      check("write.pipe-readback", r == msg.length, "rc=" + r);
      byte[] got = readBytes(seg, 16, msg.length);
      check("write.pipe-bytes", java.util.Arrays.equals(got, msg), "mismatch");
      DeviceErrno.set(DeviceErrno.EBADF);
      long z = PosixFdOps.write(fds[1], Addr.nativeAddr(seg, 0), 0L);
      check("write.zero-count", z == 0L, "rc=" + z);
      check("write.zero-preserves", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
    } finally {
      PosixFdOps.close(fds[0]);
      PosixFdOps.close(fds[1]);
      seg.close();
    }
  }

  private static void writeFailures() {
    NativeSegment seg = new NativeSegment(16);
    NativeSegment shut = new NativeSegment(16);
    shut.close();
    try {
      Addr good = Addr.nativeAddr(seg, 0);
      long rc = PosixFdOps.write(-1L, good, 4L);
      check("write.badfd", rc == -1L && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + rc + " errno=" + DeviceErrno.get());
      expectRefused("write.null-buf", () -> PosixFdOps.write(1L, null, 1L));
      expectRefused("write.pure-buf", () -> PosixFdOps.write(1L, Addr.pure(7L), 1L));
      expectRefused("write.closed-owner",
          () -> PosixFdOps.write(1L, Addr.nativeAddr(shut, 0), 1L));
      expectRefused("write.overrun", () -> PosixFdOps.write(1L, good, 17L));
    } finally {
      seg.close();
    }
  }

  private static void readEof() {
    int[] fds = pipe();
    NativeSegment seg = new NativeSegment(16);
    try {
      check("read.eof-close-w", PosixFdOps.close(fds[1]) == 0, "close w failed");
      long rc = PosixFdOps.read(fds[0], Addr.nativeAddr(seg, 0), 16L);
      check("read.eof-zero", rc == 0L, "rc=" + rc);
    } finally {
      PosixFdOps.close(fds[0]);
      seg.close();
    }
  }

  private static void readFailures() {
    NativeSegment seg = new NativeSegment(16);
    NativeSegment shut = new NativeSegment(16);
    shut.close();
    try {
      Addr good = Addr.nativeAddr(seg, 0);
      long rc = PosixFdOps.read(-1L, good, 4L);
      check("read.badfd", rc == -1L && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + rc + " errno=" + DeviceErrno.get());
      expectRefused("read.static-buf",
          () -> PosixFdOps.read(0L, Addr.staticBytes(new byte[] {'x', 0}), 1L));
      expectRefused("read.pure-buf", () -> PosixFdOps.read(0L, Addr.pure(7L), 1L));
      expectRefused("read.null-buf", () -> PosixFdOps.read(0L, null, 1L));
      expectRefused("read.closed-owner",
          () -> PosixFdOps.read(0L, Addr.nativeAddr(shut, 0), 1L));
      expectRefused("read.overrun", () -> PosixFdOps.read(0L, good, 17L));
      expectRefused("read.offset-overrun",
          () -> PosixFdOps.read(0L, Addr.nativeAddr(seg, 15), 2L));
      expectRefused("read.fd-lane", () -> PosixFdOps.read(1L << 40, good, 1L));
      check("read.refusals-preserve", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
    } finally {
      seg.close();
    }
  }

  /**
   * Direction-aware output validation rows: a read-only target and a
   * lifted-intersecting target refuse with no native call (the pipe
   * still holds the full message afterwards: the no-call proof), errno
   * untouched, and target bytes preserved. A writable native target
   * reads clean (the paired positive).
   */
  private static void readValidationRows() {
    byte[] msg = "validation-bytes".getBytes(StandardCharsets.UTF_8);

    // Read-only target refuses.
    {
      int[] fds = pipe();
      boolean wOpen = true;
      NativeSegment target = NativeSegment.readOnlyCString(new byte[32]);
      try {
        scaffoldWrite(fds[1], msg);
        // EOF, not hang: the write end closes right after seeding, so a
        // regressed guard that consumed the message leaves EOF and the
        // no-call proof fails promptly instead of blocking forever.
        check("read.readonly-seeded-eof", PosixFdOps.close(fds[1]) == 0, "seed close failed");
        wOpen = false;
        PosixFdOps.close(-1L); // prime EBADF with a genuine failing lane call
        byte[] before = readBytes(target, 0, 32);
        String m = refusedMessage(
            () -> PosixFdOps.read(fds[0], Addr.nativeAddr(target, 0), msg.length));
        check("read.readonly-refuses",
            isRefused(m, "read-only"), String.valueOf(m));
        check("read.readonly-errno", DeviceErrno.get() == DeviceErrno.EBADF,
            "errno=" + DeviceErrno.get());
        check("read.readonly-bytes",
            java.util.Arrays.equals(before, readBytes(target, 0, 32)), "target moved");
        NativeSegment sink = new NativeSegment(32);
        try {
          long rc = PosixFdOps.read(fds[0], Addr.nativeAddr(sink, 0), msg.length);
          check("read.readonly-no-call",
              rc == msg.length && java.util.Arrays.equals(readBytes(sink, 0, msg.length), msg),
              "rc=" + rc);
        } finally {
          sink.close();
        }
      } finally {
        PosixFdOps.close(fds[0]);
        if (wOpen) {
          PosixFdOps.close(fds[1]);
        }
        // target NOT closed: read-only automatic scope; close refuses.
      }
    }

    // Lifted-intersecting span refuses: [4,20) meets the cell [8,16).
    {
      int[] fds = pipe();
      boolean wOpen = true;
      NativeSegment seg = new NativeSegment(32);
      StableTable.StablePtr carrier = mkCarrier("lifted-target");
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(8L, (Object) carrier));
        scaffoldWrite(fds[1], msg);
        // EOF, not hang: see the read-only block above.
        check("read.lifted-seeded-eof", PosixFdOps.close(fds[1]) == 0, "seed close failed");
        wOpen = false;
        PosixFdOps.close(-1L);
        byte[] before = readBytes(seg, 0, 32);
        String m = refusedMessage(
            () -> PosixFdOps.read(fds[0], Addr.nativeAddr(seg, 4), 16L));
        check("read.lifted-refuses",
            isRefused(m, "lifted"), String.valueOf(m));
        check("read.lifted-errno", DeviceErrno.get() == DeviceErrno.EBADF,
            "errno=" + DeviceErrno.get());
        check("read.lifted-bytes",
            java.util.Arrays.equals(before, readBytes(seg, 0, 32)), "target moved");
        NativeSegment sink = new NativeSegment(32);
        try {
          long rc = PosixFdOps.read(fds[0], Addr.nativeAddr(sink, 0), msg.length);
          check("read.lifted-no-call",
              rc == msg.length && java.util.Arrays.equals(readBytes(sink, 0, msg.length), msg),
              "rc=" + rc);
        } finally {
          sink.close();
        }
      } finally {
        freeCarrier(carrier);
        PosixFdOps.close(fds[0]);
        if (wOpen) {
          PosixFdOps.close(fds[1]);
        }
        seg.close();
      }
    }

    // Writable native target succeeds, preserving errno.
    {
      int[] fds = pipe();
      NativeSegment seg = new NativeSegment(32);
      try {
        scaffoldWrite(fds[1], msg);
        PosixFdOps.close(-1L);
        long rc = PosixFdOps.read(fds[0], Addr.nativeAddr(seg, 0), msg.length);
        check("read.writable-ok",
            rc == msg.length && java.util.Arrays.equals(readBytes(seg, 0, msg.length), msg),
            "rc=" + rc);
        check("read.writable-preserves", DeviceErrno.get() == DeviceErrno.EBADF,
            "errno=" + DeviceErrno.get());
      } finally {
        PosixFdOps.close(fds[0]);
        PosixFdOps.close(fds[1]);
        seg.close();
      }
    }
  }

  private static void lseekFile() throws Exception {
    Path tmp = Files.createTempFile("posixfdcheck", ".bin");
    try {
      Files.write(tmp, "0123456789".getBytes(StandardCharsets.UTF_8));
      int fd = scaffoldOpen(tmp.toString(), 0);
      NativeSegment seg = new NativeSegment(8);
      try {
        check("lseek.set", PosixFdOps.lseek(fd, 4L, 0L) == 4L, "SEEK_SET failed");
        long rc = PosixFdOps.read(fd, Addr.nativeAddr(seg, 0), 3L);
        byte[] got = readBytes(seg, 0, 3);
        check("lseek.read-after-seek",
            rc == 3L && got[0] == '4' && got[1] == '5' && got[2] == '6',
            "rc=" + rc);
        check("lseek.end", PosixFdOps.lseek(fd, 0L, 2L) == 10L, "SEEK_END failed");
        check("lseek.cur-neg", PosixFdOps.lseek(fd, -2L, 1L) == 8L, "SEEK_CUR failed");
        check("lseek.rewind", PosixFdOps.lseek(fd, 0L, 0L) == 0L, "rewind failed");
        long bad = PosixFdOps.lseek(fd, 0L, 99L);
        check("lseek.bad-whence",
            bad == -1L && DeviceErrno.get() == DeviceErrno.EINVAL,
            "rc=" + bad + " errno=" + DeviceErrno.get());
        expectRefused("lseek.fd-lane", () -> PosixFdOps.lseek(-(1L << 40), 0L, 0L));
        expectRefused("lseek.whence-lane", () -> PosixFdOps.lseek(fd, 0L, 1L << 33));
      } finally {
        check("lseek.close", PosixFdOps.close(fd) == 0, "close failed");
        seg.close();
      }
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  private static void lseekPipe() {
    int[] fds = pipe();
    try {
      long rc = PosixFdOps.lseek(fds[0], 0L, 0L);
      check("lseek.pipe-espipe",
          rc == -1L && DeviceErrno.get() == PosixFdOps.ESPIPE,
          "rc=" + rc + " errno=" + DeviceErrno.get());
      check("pin.espipe-29", PosixFdOps.ESPIPE == 29, "ESPIPE=" + PosixFdOps.ESPIPE);
    } finally {
      PosixFdOps.close(fds[0]);
      PosixFdOps.close(fds[1]);
    }
  }

  private static void dupAlias() {
    int[] fds = pipe();
    NativeSegment seg = new NativeSegment(8);
    try {
      int d = PosixFdOps.dup(fds[0]);
      check("dup.ok", d >= 0 && d != fds[0] && d != fds[1], "d=" + d);
      check("dup.table-open", !PosixFdTable.isKnownClosed(d), "table says closed");
      byte[] msg = "D".getBytes(StandardCharsets.UTF_8);
      scaffoldWrite(fds[1], msg);
      long rc = PosixFdOps.read(d, Addr.nativeAddr(seg, 0), 1L);
      check("dup.alias-reads", rc == 1L && seg.getByte(0) == 'D', "rc=" + rc);
      check("dup.close-orig", PosixFdOps.close(fds[0]) == 0, "close orig failed");
      check("dup.orig-known-closed", PosixFdTable.isKnownClosed(fds[0]), "table missed close");
      // Alias survives the original's close (shared description, own fd).
      scaffoldWrite(fds[1], msg);
      long rc2 = PosixFdOps.read(d, Addr.nativeAddr(seg, 0), 1L);
      check("dup.alias-survives", rc2 == 1L, "rc=" + rc2);
      check("dup.close-alias", PosixFdOps.close(d) == 0, "close alias failed");
      check("dup.alias-known-closed", PosixFdTable.isKnownClosed(d), "table missed close");
      int bad = PosixFdOps.dup(-1L);
      check("dup.badfd", bad == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + bad + " errno=" + DeviceErrno.get());
      PosixFdOps.close(fds[1]);
    } finally {
      seg.close();
    }
  }

  private static void dup2Alias() {
    int[] fds = pipe();
    NativeSegment seg = new NativeSegment(8);
    try {
      int w = PosixFdOps.dup(fds[1]);
      // dup2(r, w): closes w, re-aliases w onto the read description.
      int rc = PosixFdOps.dup2(fds[0], fds[1]);
      check("dup2.ok", rc == fds[1], "rc=" + rc);
      byte[] msg = "Q".getBytes(StandardCharsets.UTF_8);
      scaffoldWrite(w, msg);
      long got = PosixFdOps.read(fds[1], Addr.nativeAddr(seg, 0), 1L);
      check("dup2.alias-reads", got == 1L && seg.getByte(0) == 'Q', "rc=" + got);
      // dup2 self is a no-op success.
      int self = PosixFdOps.dup2(fds[0], fds[0]);
      check("dup2.self", self == fds[0], "rc=" + self);
      int bad = PosixFdOps.dup2(-1L, fds[0]);
      check("dup2.badold", bad == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + bad + " errno=" + DeviceErrno.get());
      PosixFdOps.close(fds[0]);
      PosixFdOps.close(fds[1]);
      PosixFdOps.close(w);
    } finally {
      seg.close();
    }
  }

  private static void closeSemantics() {
    int[] fds = pipe();
    check("close.pipe-r", PosixFdOps.close(fds[0]) == 0, "close r failed");
    check("close.known-closed", PosixFdTable.isKnownClosed(fds[0]), "table missed close");
    int again = PosixFdOps.close(fds[0]);
    check("close.double-ebadf",
        again == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + again + " errno=" + DeviceErrno.get());
    int bad = PosixFdOps.close(-1L);
    check("close.badfd", bad == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + bad + " errno=" + DeviceErrno.get());
    // Success preserves a primed errno.
    check("close.pipe-w", PosixFdOps.close(fds[1]) == 0, "close w failed");
    check("close.preserves", DeviceErrno.get() == DeviceErrno.EBADF,
        "errno=" + DeviceErrno.get());
    expectRefused("close.fd-lane", () -> PosixFdOps.close(1L << 33));
  }

  private static void ftruncateFile() throws Exception {
    Path tmp = Files.createTempFile("posixfdtrunc", ".bin");
    try {
      Files.write(tmp, "hello".getBytes(StandardCharsets.UTF_8));
      int fd = scaffoldOpen(tmp.toString(), 2);
      try {
        check("ftruncate.grow", PosixFdOps.ftruncate(fd, 10L) == 0, "grow failed");
        check("ftruncate.grown-size", PosixFdOps.lseek(fd, 0L, 2L) == 10L, "size wrong");
        check("ftruncate.shrink", PosixFdOps.ftruncate(fd, 3L) == 0, "shrink failed");
        check("ftruncate.shrunk-size", PosixFdOps.lseek(fd, 0L, 2L) == 3L, "size wrong");
        check("ftruncate.content-size", Files.size(tmp) == 3L, "file size wrong");
        int neg = PosixFdOps.ftruncate(fd, -1L);
        check("ftruncate.negative-einval",
            neg == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
            "rc=" + neg + " errno=" + DeviceErrno.get());
      } finally {
        PosixFdOps.close(fd);
      }
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  private static void ftruncateFailures() {
    int bad = PosixFdOps.ftruncate(-1L, 0L);
    check("ftruncate.badfd", bad == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + bad + " errno=" + DeviceErrno.get());
    int[] fds = pipe();
    try {
      int rc = PosixFdOps.ftruncate(fds[1], 5L);
      check("ftruncate.pipe-einval",
          rc == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
          "rc=" + rc + " errno=" + DeviceErrno.get());
    } finally {
      PosixFdOps.close(fds[0]);
      PosixFdOps.close(fds[1]);
    }
  }

  /**
   * FFI-A4 lifecycle: unknown-source description materialization. A scaffold
   * pipe fd is unknown to the mirror; the first successful dup must record
   * the source with the same fresh id as the target, and a second dup of
   * the same source must reuse that id (not mint a distinct one).
   */
  private static void lifecycleUnknownSource() {
    int[] fds = pipe();
    int d1 = -1;
    int d2 = -1;
    try {
      int src = fds[0];
      PosixFdTable.forgetForTest(src);
      check("lifecycle.unknown-src-starts-unknown",
          PosixFdTable.describeForTest(src) == -1L && !PosixFdTable.isKnownClosed(src),
          "src=" + src + " desc=" + PosixFdTable.describeForTest(src));
      d1 = PosixFdOps.dup(src);
      long srcDesc = PosixFdTable.describeForTest(src);
      long d1Desc = PosixFdTable.describeForTest(d1);
      check("lifecycle.unknown-src-materialized",
          d1 >= 0 && srcDesc != -1L && srcDesc == d1Desc,
          "src=" + srcDesc + " d1=" + d1Desc);
      d2 = PosixFdOps.dup(src);
      long d2Desc = PosixFdTable.describeForTest(d2);
      check("lifecycle.unknown-src-stable",
          d2 >= 0 && d2Desc == srcDesc,
          "d2=" + d2Desc + " src=" + srcDesc);
      check("lifecycle.unknown-src-open",
          !PosixFdTable.isKnownClosed(src)
              && !PosixFdTable.isKnownClosed(d1)
              && !PosixFdTable.isKnownClosed(d2),
          "closed-bit wrong");
    } finally {
      if (d2 >= 0) {
        PosixFdOps.close(d2);
      }
      if (d1 >= 0) {
        PosixFdOps.close(d1);
      }
      PosixFdOps.close(fds[0]);
      PosixFdOps.close(fds[1]);
    }
  }

  /**
   * Wait until {@code worker} blocks on the held lifecycle monitor (monitor
   * entry), or until {@code timeoutMs} elapses. Call only while holding the
   * lifecycle lock: {@code Thread.sleep} does not release it, so a worker
   * attempting close/dup/dup2/closed-bit must reach BLOCKED. Returns false
   * when the worker died or never blocked in time.
   */
  private static boolean awaitBlocked(Thread worker, long timeoutMs) throws InterruptedException {
    long deadline = System.currentTimeMillis() + timeoutMs;
    while (true) {
      if (!worker.isAlive()) {
        return false;
      }
      if (worker.getState() == Thread.State.BLOCKED) {
        return true;
      }
      if (System.currentTimeMillis() >= deadline) {
        return worker.isAlive() && worker.getState() == Thread.State.BLOCKED;
      }
      Thread.sleep(5);
    }
  }

  /**
   * Kernel validity probe for lifecycle pipes: {@code lseek} never takes the
   * lifecycle lock in either Ops revision, so it samples kernel state while
   * the main thread holds the monitor. Valid pipes answer ESPIPE; closed or
   * free numbers answer EBADF. A valid regular file (rc &gt;= 0) also counts
   * as valid; any other shape is a loud failure.
   */
  private static boolean kernelProbeValid(int fd) {
    long rc = PosixFdOps.lseek(fd, 0L, 0L);
    int errno = DeviceErrno.get();
    if (rc == -1L && errno == DeviceErrno.EBADF) {
      return false;
    }
    if (rc == -1L && errno == PosixFdOps.ESPIPE) {
      return true;
    }
    if (rc >= 0L) {
      return true;
    }
    throw new IllegalStateException(
        "kernel probe unexpected rc=" + rc + " errno=" + errno + " fd=" + fd);
  }

  /**
   * Join {@code worker} within {@code timeoutMs}; when it stays alive, record
   * {@code what} as failed and halt the owned test process instead of
   * reclaiming fixtures or allocating further fds beneath a live actor.
   */
  private static void joinOrHalt(Thread worker, long timeoutMs, String what)
      throws InterruptedException {
    worker.join(timeoutMs);
    if (worker.isAlive()) {
      check(what, false, "worker still alive after "
          + timeoutMs + "ms; halting to avoid fd reuse beneath live worker");
      System.out.println("PosixFdCheck: FATAL " + what
          + " worker alive; halting (failures so far: " + FAILURES + ")");
      System.exit(1);
      throw new IllegalStateException("halt refused after live worker: " + what);
    }
  }

  /**
   * B-dup kernel ordering: the lowest-free victim stays free in the kernel
   * while the worker is held on the monitor (new Ops), versus already
   * allocated (old syscall-before-lock). The victim is discovered as the
   * probe dup's own number, freed again, so it is the deterministic
   * lowest-free target for the worker's dup.
   */
  private static void lifecycleDupKernelOrdered(Object lock) throws Exception {
    int[] fds = pipe();
    int[] tmp = pipe();
    Thread worker = null;
    AtomicInteger dupOut = new AtomicInteger(-99);
    AtomicReference<Throwable> dupErr = new AtomicReference<>();
    try {
      check("lifecycle.dup-victim-seed-close",
          PosixFdOps.close(tmp[0]) == 0, "seed close failed");
      int probe = PosixFdOps.dup(fds[0]);
      check("lifecycle.dup-victim-probe", probe >= 0, "probe dup failed");
      if (probe < 0) {
        return;
      }
      check("lifecycle.dup-victim-free", PosixFdOps.close(probe) == 0, "free failed");
      final int src = fds[0];
      final int vic = probe;
      worker = new Thread(
          () -> {
            try {
              dupOut.set(PosixFdOps.dup(src));
            } catch (Throwable t) {
              dupErr.set(t);
            }
          });
      synchronized (lock) {
        worker.start();
        boolean blocked = awaitBlocked(worker, 2000);
        check("lifecycle.dup-attempted", blocked && worker.isAlive(),
            "state=" + worker.getState() + " alive=" + worker.isAlive());
        boolean vicValid = kernelProbeValid(vic);
        check("lifecycle.dup-kernel-still-free", !vicValid,
            "victim " + vic + " valid under lock (syscall-before-lock)");
        check("lifecycle.dup-blocks-under-close-lock",
            worker.isAlive() && dupOut.get() == -99 && dupErr.get() == null,
            "alive=" + worker.isAlive() + " out=" + dupOut.get() + " err=" + dupErr.get());
      }
      joinOrHalt(worker, 5000, "lifecycle.dup-completes-after-release");
      check("lifecycle.dup-completes-after-release",
          !worker.isAlive() && dupErr.get() == null && dupOut.get() >= 0,
          "alive=" + worker.isAlive() + " err=" + dupErr.get() + " out=" + dupOut.get());
      int d = dupOut.get();
      if (d >= 0) {
        try {
          check("lifecycle.dup-target-is-victim", d == vic, "d=" + d + " victim=" + vic);
          check("lifecycle.reused-not-known-closed",
              !PosixFdTable.isKnownClosed(d) && !PosixFdTable.isKnownClosed(fds[0]),
              "d=" + d);
        } finally {
          PosixFdOps.close(d);
        }
      }
    } finally {
      if (worker != null && worker.isAlive()) {
        try {
          worker.join(5000);
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
        }
        if (worker.isAlive()) {
          System.out.println("PosixFdCheck: FATAL lifecycle dup worker alive; halting");
          System.exit(1);
        }
      }
      PosixFdOps.close(fds[0]);
      PosixFdOps.close(fds[1]);
      PosixFdOps.close(tmp[1]);
    }
  }

  /**
   * B-close kernel ordering: the victim stays valid in the kernel while the
   * worker is held on the monitor (new Ops), versus already closed (old
   * syscall-before-lock). The lseek probe runs under the held monitor and
   * never takes the lifecycle lock itself.
   */
  private static void lifecycleCloseKernelOrdered(Object lock) throws Exception {
    int[] fds = pipe();
    Thread worker = null;
    AtomicInteger closeOut = new AtomicInteger(-99);
    AtomicReference<Throwable> closeErr = new AtomicReference<>();
    try {
      final int victim = fds[0];
      worker = new Thread(
          () -> {
            try {
              closeOut.set(PosixFdOps.close(victim));
            } catch (Throwable t) {
              closeErr.set(t);
            }
          });
      synchronized (lock) {
        worker.start();
        boolean blocked = awaitBlocked(worker, 2000);
        check("lifecycle.close-attempted", blocked && worker.isAlive(),
            "state=" + worker.getState() + " alive=" + worker.isAlive());
        boolean stillValid = kernelProbeValid(victim);
        check("lifecycle.close-kernel-still-open", stillValid,
            "victim " + victim + " closed under lock (syscall-before-lock)");
        check("lifecycle.close-blocks-under-lock",
            worker.isAlive() && closeOut.get() == -99 && closeErr.get() == null,
            "alive=" + worker.isAlive() + " out=" + closeOut.get());
      }
      joinOrHalt(worker, 5000, "lifecycle.close-completes-after-release");
      check("lifecycle.close-completes-after-release",
          !worker.isAlive() && closeErr.get() == null && closeOut.get() == 0,
          "alive=" + worker.isAlive() + " err=" + closeErr.get() + " out=" + closeOut.get());
      check("lifecycle.close-committed",
          PosixFdTable.isKnownClosed(fds[0]), "table missed close");
      PosixFdTable.forgetForTest(fds[0]);
    } finally {
      if (worker != null && worker.isAlive()) {
        try {
          worker.join(5000);
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
        }
        if (worker.isAlive()) {
          System.out.println("PosixFdCheck: FATAL lifecycle close worker alive; halting");
          System.exit(1);
        }
      }
      if (closeOut.get() != 0) {
        PosixFdOps.close(fds[0]);
      }
      PosixFdOps.close(fds[1]);
    }
  }

  /**
   * B-dup2 kernel ordering onto a closed target: the victim stays closed in
   * the kernel while the worker is held (new Ops), versus already reopened
   * (old syscall-before-lock). The over-open dup2 shape stays covered by the
   * sequential dup2Alias rows; this row pins the lifecycle ordering.
   */
  private static void lifecycleDup2KernelOrdered(Object lock) throws Exception {
    int[] fdsS = pipe();
    int[] fdsV = pipe();
    Thread worker = null;
    AtomicInteger dup2Out = new AtomicInteger(-99);
    AtomicReference<Throwable> dup2Err = new AtomicReference<>();
    try {
      check("lifecycle.dup2-victim-seed-close",
          PosixFdOps.close(fdsV[0]) == 0, "seed close failed");
      final int src = fdsS[0];
      final int vic = fdsV[0];
      worker = new Thread(
          () -> {
            try {
              dup2Out.set(PosixFdOps.dup2(src, vic));
            } catch (Throwable t) {
              dup2Err.set(t);
            }
          });
      synchronized (lock) {
        worker.start();
        boolean blocked = awaitBlocked(worker, 2000);
        check("lifecycle.dup2-attempted", blocked && worker.isAlive(),
            "state=" + worker.getState() + " alive=" + worker.isAlive());
        boolean vicValid = kernelProbeValid(vic);
        check("lifecycle.dup2-kernel-still-closed", !vicValid,
            "victim " + vic + " valid under lock (syscall-before-lock)");
        check("lifecycle.dup2-blocks-under-lock",
            worker.isAlive() && dup2Out.get() == -99 && dup2Err.get() == null,
            "alive=" + worker.isAlive() + " out=" + dup2Out.get());
      }
      joinOrHalt(worker, 5000, "lifecycle.dup2-completes-after-release");
      check("lifecycle.dup2-completes-after-release",
          !worker.isAlive() && dup2Err.get() == null && dup2Out.get() == fdsV[0],
          "alive=" + worker.isAlive() + " err=" + dup2Err.get() + " out=" + dup2Out.get());
      if (dup2Out.get() == fdsV[0]) {
        check("lifecycle.dup2-committed",
            !PosixFdTable.isKnownClosed(fdsV[0])
                && PosixFdTable.describeForTest(fdsV[0])
                    == PosixFdTable.describeForTest(fdsS[0]),
            "target closed or id split");
      }
    } finally {
      if (worker != null && worker.isAlive()) {
        try {
          worker.join(5000);
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
        }
        if (worker.isAlive()) {
          System.out.println("PosixFdCheck: FATAL lifecycle dup2 worker alive; halting");
          System.exit(1);
        }
      }
      PosixFdOps.close(fdsS[0]);
      PosixFdOps.close(fdsS[1]);
      PosixFdOps.close(fdsV[0]);
      PosixFdOps.close(fdsV[1]);
    }
  }

  /**
   * Stale-commit ordering: a worker close held on the monitor, then a main
   * reentrant dup2 reuses the victim, then release. New Ops closes after the
   * reuse (table and kernel agree closed); old Ops already closed before the
   * reuse and later commits stale closed over the live reuse (table closed,
   * kernel open).
   */
  private static void lifecycleStaleCommit(Object lock) throws Exception {
    int[] fdsV = pipe();
    int[] fdsS = pipe();
    Thread worker = null;
    AtomicInteger closeOut = new AtomicInteger(-99);
    AtomicReference<Throwable> closeErr = new AtomicReference<>();
    try {
      final int victim = fdsV[0];
      final int src = fdsS[0];
      worker = new Thread(
          () -> {
            try {
              closeOut.set(PosixFdOps.close(victim));
            } catch (Throwable t) {
              closeErr.set(t);
            }
          });
      synchronized (lock) {
        worker.start();
        boolean blocked = awaitBlocked(worker, 2000);
        check("lifecycle.stale-close-attempted", blocked && worker.isAlive(),
            "state=" + worker.getState() + " alive=" + worker.isAlive());
        boolean stillValid = kernelProbeValid(victim);
        check("lifecycle.stale-kernel-still-open", stillValid,
            "victim " + victim + " closed under lock (syscall-before-lock)");
        int re = PosixFdOps.dup2(src, victim);
        check("lifecycle.stale-reuse-dup2", re == victim,
            "re=" + re + " victim=" + victim);
        check("lifecycle.stale-blocks-under-lock",
            worker.isAlive() && closeOut.get() == -99 && closeErr.get() == null,
            "alive=" + worker.isAlive() + " out=" + closeOut.get());
      }
      joinOrHalt(worker, 5000, "lifecycle.stale-close-completes");
      check("lifecycle.stale-close-completes",
          !worker.isAlive() && closeErr.get() == null && closeOut.get() == 0,
          "alive=" + worker.isAlive() + " err=" + closeErr.get() + " out=" + closeOut.get());
      boolean tableClosed = PosixFdTable.isKnownClosed(victim);
      boolean kernelValid = kernelProbeValid(victim);
      check("lifecycle.stale-table-closed", tableClosed, "table not closed");
      check("lifecycle.stale-kernel-closed", !kernelValid,
          "kernel still valid but table closed (stale commit)");
      check("lifecycle.stale-consistent", tableClosed == !kernelValid,
          "table=" + tableClosed + " kernelValid=" + kernelValid);
    } finally {
      if (worker != null && worker.isAlive()) {
        try {
          worker.join(5000);
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
        }
        if (worker.isAlive()) {
          System.out.println("PosixFdCheck: FATAL lifecycle stale worker alive; halting");
          System.exit(1);
        }
      }
      PosixFdOps.close(fdsV[0]);
      PosixFdOps.close(fdsV[1]);
      PosixFdOps.close(fdsS[0]);
      PosixFdOps.close(fdsS[1]);
    }
  }

  /**
   * Closed-bit observation blocks under the same lifecycle. No syscall, so
   * no kernel ordering applies; this pins Table linearization only.
   */
  private static void lifecycleClosedBitBlocks(Object lock) throws Exception {
    AtomicReference<Boolean> bitOut = new AtomicReference<>();
    AtomicReference<Throwable> bitErr = new AtomicReference<>();
    Thread worker = new Thread(
        () -> {
          try {
            bitOut.set(Boolean.valueOf(PosixFdTable.isKnownClosed(424242)));
          } catch (Throwable t) {
            bitErr.set(t);
          }
        });
    synchronized (lock) {
      worker.start();
      boolean blocked = awaitBlocked(worker, 2000);
      check("lifecycle.closed-bit-attempted", blocked && worker.isAlive(),
          "state=" + worker.getState() + " alive=" + worker.isAlive());
      check("lifecycle.closed-bit-blocks-under-lock",
          worker.isAlive() && bitOut.get() == null && bitErr.get() == null,
          "alive=" + worker.isAlive() + " out=" + bitOut.get());
    }
    joinOrHalt(worker, 5000, "lifecycle.closed-bit-completes-after-release");
    check("lifecycle.closed-bit-completes-after-release",
        !worker.isAlive() && bitErr.get() == null && Boolean.FALSE.equals(bitOut.get()),
        "alive=" + worker.isAlive() + " err=" + bitErr.get() + " out=" + bitOut.get());
  }

  /**
   * FFI-A4 lifecycle: A-close-pauses / B-dup-reuses / A-resumes must be
   * impossible through the public lanes. Main holds the owned lifecycle
   * monitor (simulating A paused inside close's kernel+mirror
   * transaction); a worker B attempting dup/close/dup2/closed-bit must
   * block until A commits, then complete with a consistent mirror. Each
   * row waits for BLOCKED (not sleep), samples kernel fd state under the
   * held monitor via lseek, and halts rather than reclaiming beneath a
   * live worker. Old syscall-before-lock Ops fails the kernel rows and the
   * stale-commit consistency; new Ops passes.
   */
  private static void lifecycleCloseDupSerialized() throws Exception {
    Object lock = PosixFdTable.lifecycleLock();
    check("lifecycle.lock-stable", lock == PosixFdTable.lifecycleLock(), "lock moved");

    lifecycleDupKernelOrdered(lock);

    lifecycleCloseKernelOrdered(lock);

    lifecycleDup2KernelOrdered(lock);
    lifecycleStaleCommit(lock);

    lifecycleClosedBitBlocks(lock);
  }

  private static void unlockFileRows() {
    // The proven-disabled body: every id returns 1, errno preserved.
    PosixFdOps.close(-1L);
    for (long id : new long[] {0L, 1L, 2L, 99L, Long.MAX_VALUE}) {
      int rc = PosixFdTable.unlockFile(id);
      check("unlock.const-1." + id, rc == 1, "rc=" + rc);
    }
    check("unlock.preserves", DeviceErrno.get() == DeviceErrno.EBADF,
        "errno=" + DeviceErrno.get());
  }

  private static void seekConsts() {
    check("seek.set-0", PosixFdOps.seekSet() == 0, "got=" + PosixFdOps.seekSet());
    check("seek.cur-1", PosixFdOps.seekCur() == 1, "got=" + PosixFdOps.seekCur());
    check("seek.end-2", PosixFdOps.seekEnd() == 2, "got=" + PosixFdOps.seekEnd());
    DeviceErrno.set(DeviceErrno.EPIPE);
    PosixFdOps.seekSet();
    PosixFdOps.seekCur();
    PosixFdOps.seekEnd();
    check("seek.errno-untouched", DeviceErrno.get() == DeviceErrno.EPIPE,
        "errno=" + DeviceErrno.get());
  }

  public static void main(String[] args) throws Exception {
    profileGate();
    existingHelperPins();
    readPipeRoundtrip();
    writePipeRoundtrip();
    writeFailures();
    readEof();
    readFailures();
    readValidationRows();
    lseekFile();
    lseekPipe();
    dupAlias();
    dup2Alias();
    closeSemantics();
    lifecycleUnknownSource();
    lifecycleCloseDupSerialized();
    ftruncateFile();
    ftruncateFailures();
    unlockFileRows();
    seekConsts();
    System.out.println("PosixFdCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + FAILURES);
      System.exit(1);
    }
  }
}
