// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * A signed-32 CDev guest on a Linux host. The real fdStat path
 * reads st_dev even on a pipe, before it decides whether to lock a
 * regular file. Opening the metrics stream used to refuse on Linux.
 */
public final class StatDeviceGuestCheck {
  private StatDeviceGuestCheck() {}

  private static void refuses(Addr pointer, String part) {
    try {
      PosixStatFieldsOps.statDevice(pointer);
    } catch (IllegalStateException | IndexOutOfBoundsException e) {
      if (String.valueOf(e.getMessage()).contains(part)) {
        return;
      }
      throw e;
    }
    throw new AssertionError("expected refusal for " + part);
  }

  public static void main(String[] args) {
    String os = System.getProperty("os.name");
    String arch = System.getProperty("os.arch");
    try {
      for (String host : new String[] {"amd64", "aarch64"}) {
        System.setProperty("os.name", "Linux");
        System.setProperty("os.arch", host);
        int size = PosixTermOps.statStructSize();
        try (NativeSegment segment = new NativeSegment(size + 8)) {
          Addr base = segment.addr(8);
          segment.setLong(16, -1L);
          for (long dev : new long[] {0, 1, 0x103L, Integer.MAX_VALUE}) {
            segment.setLong(8, dev);
            if (PosixStatFieldsOps.statDevice(base) != dev
                || PosixStatFieldsOps.statInode(base) != -1L) {
              throw new AssertionError("device or adjacent inode mismatch on " + host);
            }
          }
          for (long bad : new long[] {1L << 31, 1L << 32, (1L << 32) + 1, Long.MIN_VALUE, -1L}) {
            segment.setLong(8, bad);
            refuses(base, "dev_t");
          }
          refuses(segment.addr(9), "statDevice");
        }
      }
    } finally {
      System.setProperty("os.name", os);
      System.setProperty("os.arch", arch);
    }
    System.out.println("Linux statDevice checked narrowing passed");
  }
}
