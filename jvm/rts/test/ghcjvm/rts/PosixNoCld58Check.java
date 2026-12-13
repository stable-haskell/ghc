// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Exercise the actual disposition in an isolated test process. No signals are sent. */
public final class PosixNoCld58Check {
  private PosixNoCld58Check() {}

  private static void check(boolean ok, String message) {
    if (!ok) throw new AssertionError(message);
  }

  public static void main(String[] args) throws InterruptedException {
    check(PosixSignalOps.readNoCldstop() == 0L, "default nocldstop");
    for (long value : new long[] {1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0L}) {
      PosixSignalOps.writeNoCldstop(value);
      check(PosixSignalOps.readNoCldstop() == value, "HsInt round trip");
    }
    Thread writer = new Thread(() -> PosixSignalOps.writeNoCldstop(1L));
    writer.start();
    writer.join();
    check(PosixSignalOps.readNoCldstop() == 1L, "published cell");
    if (args.length == 0) return;
    if (args.length != 1 || !"--native".equals(args[0])) throw new IllegalArgumentException();
    PosixSignalOps.selectNativeProfile();
    boolean darwin = System.getProperty("os.name").startsWith("Mac");
    int chld = darwin ? 20 : 17;
    // The pinned Darwin SDK and Linux asm-generic/signal-defs.h.
    int expected = darwin ? 8 : 1;
    int[] saved = PosixSignalOps.describe(chld);
    check(saved[0] == PosixSignalOps.KIND_DFL, "test must own default SIGCHLD");
    try {
      for (long value : new long[] {0L, Long.MIN_VALUE, 1L, 0L}) {
        PosixSignalOps.writeNoCldstop(value);
        int rc = PosixSignalOps.install(chld, SignalHandlerStore.STG_SIG_DFL);
        check(rc == SignalHandlerStore.STG_SIG_DFL, "install failed");
        int actual = PosixSignalOps.describe(chld)[1] & expected;
        check(actual == (value == 0 ? 0 : expected), "wrong SA_NOCLDSTOP");
        PosixSignalOps.writeNoCldstop(~value);
        check((PosixSignalOps.describe(chld)[1] & expected) == actual,
            "cell update must leave existing disposition alone");
      }
    } finally {
      PosixSignalOps.writeNoCldstop(0L);
      PosixSignalOps.restoreDisposition(chld, saved[0], saved[1]);
    }
    System.out.println("PosixNoCld58Check: native ok");
  }
}
