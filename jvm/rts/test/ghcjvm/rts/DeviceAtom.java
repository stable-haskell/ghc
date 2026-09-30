// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;

/**
 * DV5-1 atomicity probe: one write of N bytes to fd 1, report on stderr.
 *
 * <p>Stdout is the pipe under test (the differential wires it to a nonblocking
 * pipe with controlled free space); the single (ret, errno) report goes to
 * stderr, which is captured. The written bytes are {@code 'x'}; the fill bytes
 * are the differential's choice, so the drained pipe proves how much landed.
 * Mirrors the review's {@code atom.py} shape: a nonblocking pipe with room
 * {@code < n <= PIPE_BUF} must answer -1/EAGAIN with nothing written.
 */
public final class DeviceAtom {
  private DeviceAtom() {}

  /**
   * @param argv a single decimal byte count
   */
  public static void main(String[] argv) throws Exception {
    if (argv.length != 1) {
      System.err.println("usage: DeviceAtom <bytes>");
      System.exit(2);
    }
    int n = Integer.parseInt(argv[0]);
    byte[] buf = new byte[n];
    Arrays.fill(buf, (byte) 'x');
    Addr addr = Addr.staticBytes(buf);
    long ret = DeviceWrite.write(1L, addr, n);
    int err = DeviceErrno.get();
    String report = "ret=" + ret + " errno=" + err + "\n";
    System.err.write(report.getBytes(StandardCharsets.UTF_8));
    System.err.flush();
  }
}
