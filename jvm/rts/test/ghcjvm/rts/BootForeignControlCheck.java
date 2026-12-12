// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.util.Arrays;

/** Native LP64 boundary and in-memory trace checks for the production boot calls. */
public final class BootForeignControlCheck {
  private BootForeignControlCheck() {}

  private static void check(boolean value, String message) {
    if (!value) {
      throw new AssertionError(message);
    }
  }

  private static void refused(Runnable action, String message) {
    try {
      action.run();
    } catch (IllegalStateException | IndexOutOfBoundsException expected) {
      return;
    }
    throw new AssertionError(message);
  }

  private static void nativeCalls() {
    boolean darwin = PosixLibcLookup.isDarwinOs(System.getProperty("os.name", ""));
    int getLock = darwin ? 7 : 5;
    int bytes = darwin ? 24 : 32;
    NativeSegment memory = new NativeSegment(bytes);
    try {
      Addr cell = Addr.nativeAddr(memory, 0);
      // A guest cannot supply another fcntl command and get a write of
      // an unrelated data structure into the validated flock span.
      check(PosixFdOps.fcntlAddr(-1, 0, cell) == -1
          && DeviceErrno.get() == DeviceErrno.EINVAL, "unrelated fcntl command");
      check(PosixFdOps.fcntlAddr(-1, getLock, cell) == -1
          && DeviceErrno.get() == DeviceErrno.EBADF, "full flock span");
      refused(() -> PosixFdOps.fcntlAddr(-1, getLock, Addr.nativeAddr(memory, 1)),
          "short flock accepted");
      refused(() -> PosixFdOps.fcntlAddr(-1, getLock, Addr.pure(1)), "pure flock accepted");

      // Waiting for oneself always fails with ECHILD. No child process
      // is created or reaped, and a failed wait must not write status.
      int self = PosixPidOps.getpid();
      cell.writeInt32OffAt(0, 123456);
      check(PosixPidOps.waitpid(self, cell, 0) == -1
          && DeviceErrno.get() == DeviceErrno.ECHILD, "self wait");
      check(cell.readInt32OffAt(0) == 123456, "failed wait wrote status");
      check(PosixPidOps.waitpid(self, Addr.nullAddr(), 0) == -1
          && DeviceErrno.get() == DeviceErrno.ECHILD, "null status");
      refused(() -> PosixPidOps.waitpid(self, Addr.nativeAddr(memory, bytes - 3), 0),
          "short waitpid status accepted");
      check(PosixPidOps.waitpid(self, cell, -1) == -1
          && DeviceErrno.get() == DeviceErrno.EINVAL, "invalid wait options");
    } finally {
      memory.close();
    }
  }

  private static void trace() {
    TraceSink.resetForTest();
    TraceSink.flushEventLog(Addr.nullAddr());
    check(TraceSink.flushedThroughSeq() == -1, "flush on disabled trace sink");
    TraceSink.setEnabled(true);
    try {
      Fiber f = new Fiber(65536L, 1024, true);
      NativeSegment msg = NativeSegment.readOnlyCString(new byte[] {65, 0});
      TraceSink.traceEvent(f, Addr.nativeAddr(msg, 0));
      TraceSink.flushEventLog(Addr.nullAddr());
      TraceSink.traceEvent(f, Addr.nativeAddr(msg, 0));
      var events = TraceSink.drain();
      check(events.size() == 2, "flush must preserve pending trace events");
      check(events.get(0).seq() == TraceSink.flushedThroughSeq()
          && events.get(1).seq() > TraceSink.flushedThroughSeq(), "trace flush boundary");
    } finally {
      TraceSink.resetForTest();
    }
  }

  public static void main(String[] args) {
    refused(() -> PosixFdOps.fcntlAddr(-1, PosixLibcLookup.isDarwinOs(System.getProperty("os.name", "")) ? 7 : 5, Addr.nativeAddr(new NativeSegment(32), 0)), "pure fcntl bound");
    PosixFdOps.selectNativeProfile();
    nativeCalls();
    trace();
    var bytes = new ByteArrayOutputStream();
    PrintStream prior = System.err;
    try (var stream = new PrintStream(bytes)) {
      System.setErr(stream);
      RtsErrorAndMonadOps.debugErrLn(new byte[] {-1, 0, 88});
    } finally {
      System.setErr(prior);
    }
    check(Arrays.equals(bytes.toByteArray(), new byte[] {-1, 10}), "raw debug bytes and NUL");
    System.out.println("BootForeignControlCheck: ok");
  }
}
