// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.HexFormat;

/**
 * H2a (fix H2-1): fd-1 capture probe for {@link FdWrite}.
 *
 * <p>Usage: {@code FdWriteProbe <hex-payload> <token> <count>}. Builds a
 * static address over the payload, moves it by {@code plusAddr# token}, and
 * writes {@code count} bytes to fd 1. Only the written bytes go to stdout;
 * diagnostics go to stderr. Exits 0 when the write returns {@code count},
 * 2 otherwise (bad usage, short write, or a loud RTS refusal).
 *
 * <p>{@link H2aCStringCheck} runs this in a child process so the written
 * bytes are captured without polluting the check's own stdout line count.
 */
public final class FdWriteProbe {
  private FdWriteProbe() {}

  public static void main(String[] args) {
    if (args.length != 3) {
      System.err.println("usage: FdWriteProbe <hex-payload> <token> <count>");
      System.exit(2);
      return;
    }
    try {
      byte[] payload = HexFormat.of().parseHex(args[0]);
      long token = Long.parseLong(args[1]);
      long count = Long.parseLong(args[2]);
      Addr addr = Addr.staticBytes(payload).plus(token);
      long n = FdWrite.write(1, addr, count);
      if (n != count) {
        System.err.println("short write: " + n + " != " + count);
        System.exit(2);
      }
    } catch (Throwable t) {
      System.err.println("refused: " + t);
      System.exit(2);
    }
  }
}
