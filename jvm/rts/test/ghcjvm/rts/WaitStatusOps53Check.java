// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused triad for {@link WaitStatusOps} (slot waitstat53, Goal 0037):
 * the seven {@code <sys/wait.h>} macros bound by the pinned
 * {@code unix-2.8.8.0} capi wrappers.
 *
 * <ul>
 *   <li>regression: the canonical exited/signaled/stopped statuses
 *       decode as the C macros decode them (these wrappers were
 *       refused in production lowering before this class);</li>
 *   <li>positive: both pinned profiles (Darwin {@code sys/wait.h},
 *       Linux glibc {@code bits/waitstatus.h}) agree on canonical
 *       statuses and diverge exactly where the headers diverge —
 *       the continued encodings ({@code 0x137f} vs {@code 0xffff}),
 *       unmasked vs masked {@code WSTOPSIG} high bits, and negative
 *       status words; the core mask returns raw {@code 128};</li>
 *   <li>negative: a null {@code os.name} probe and an unpinned
 *       platform refuse fail-closed.</li>
 * </ul>
 *
 * <p>Expected values are read off the header macro definitions, not
 * from the implementation. Run:
 * {@code java -cp <rts>:<rts-test> ghcjvm.rts.WaitStatusOps53Check}
 */
public final class WaitStatusOps53Check {
  private WaitStatusOps53Check() {}

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      throw new AssertionError(name + (detail == null ? "" : ": " + detail));
    }
  }

  private static void eq(String name, int want, int got) {
    check(name, want == got, "want " + want + " saw " + got);
  }

  public static void main(String[] args) {
    boolean[] profiles = {true, false};
    String[] pname = {"darwin", "linux"};

    // Regression/positive: canonical statuses decode identically on
    // both profiles. Rows: status, exited, exitstatus, signaled,
    // termsig, core.
    int[][] canonical = {
      {0x000, 1, 0, 0, 0, 0},     // exited 0
      {0x300, 1, 3, 0, 0, 0},     // exited 3
      {0x7f000300, 1, 3, 0, 0, 0}, // exited 3, high bits masked away
      {0x009, 0, 0, 1, 9, 0},     // signaled 9
      {0x089, 0, 0, 1, 9, 128},   // signaled 9, core mask raw 128
      {0x07e, 0, 0, 1, 0x7e, 0},  // signaled boundary 0x7e
      {0x380, 1, 3, 0, 0, 128},   // exited 3 with core bit set
    };
    for (int p = 0; p < profiles.length; p++) {
      boolean d = profiles[p];
      for (int i = 0; i < canonical.length; i++) {
        int[] r = canonical[i];
        eq(pname[p] + "-exited-" + i, r[1], WaitStatusOps.wifExitedOn(d, r[0]));
        eq(pname[p] + "-exitstatus-" + i, r[2], WaitStatusOps.wExitStatusOn(d, r[0]));
        eq(pname[p] + "-signaled-" + i, r[3], WaitStatusOps.wifSignaledOn(d, r[0]));
        eq(pname[p] + "-termsig-" + i, r[4], WaitStatusOps.wTermSigOn(d, r[0]));
        eq(pname[p] + "-core-" + i, r[5], WaitStatusOps.wCoreDumpOn(d, r[0]));
        eq(pname[p] + "-stopped-" + i, 0, WaitStatusOps.wifStoppedOn(d, r[0]));
      }
    }

    // Positive: stopped canonical (sig 20) agrees; continued encodings
    // and high bits diverge exactly per the headers.
    int stopped20 = 0x147f;
    eq("darwin-stopped20", 1, WaitStatusOps.wifStoppedOn(true, stopped20));
    eq("linux-stopped20", 1, WaitStatusOps.wifStoppedOn(false, stopped20));
    eq("darwin-stopsig20", 20, WaitStatusOps.wStopSigOn(true, stopped20));
    eq("linux-stopsig20", 20, WaitStatusOps.wStopSigOn(false, stopped20));
    // Darwin continued (SIGCONT 0x13 stop): not stopped on Darwin,
    // an ordinary stop on Linux.
    eq("darwin-continued-not-stopped", 0, WaitStatusOps.wifStoppedOn(true, 0x137f));
    eq("linux-0x137f-stopped", 1, WaitStatusOps.wifStoppedOn(false, 0x137f));
    // Linux continued (whole word 0xffff): not stopped on Linux,
    // a stop with sig 255 on Darwin.
    eq("linux-continued-not-stopped", 0, WaitStatusOps.wifStoppedOn(false, 0xffff));
    eq("darwin-0xffff-stopped", 1, WaitStatusOps.wifStoppedOn(true, 0xffff));
    eq("darwin-0xffff-stopsig", 255, WaitStatusOps.wStopSigOn(true, 0xffff));
    eq("linux-0xffff-stopsig", 255, WaitStatusOps.wStopSigOn(false, 0xffff));
    eq("linux-0xffff-core", 128, WaitStatusOps.wCoreDumpOn(false, 0xffff));
    // Near-miss continued words are stops on both profiles.
    eq("darwin-highbits-continued-near-miss", 1, WaitStatusOps.wifStoppedOn(true, 0x0100137f));
    eq("linux-highbits-continued-near-miss", 0, WaitStatusOps.wifStoppedOn(false, 0x0001ffff));
    eq("darwin-0x1ffff-stopped", 1, WaitStatusOps.wifStoppedOn(true, 0x0001ffff));
    // WSTOPSIG high bits: Darwin unmasked shift, Linux masked byte.
    eq("darwin-stopsig-unmasked", 0x123456, WaitStatusOps.wStopSigOn(true, 0x1234567f));
    eq("linux-stopsig-masked", 0x56, WaitStatusOps.wStopSigOn(false, 0x1234567f));
    eq("darwin-stopsig-high-exit", 0x7f0003, WaitStatusOps.wStopSigOn(true, 0x7f000300));
    eq("linux-stopsig-high-exit", 3, WaitStatusOps.wStopSigOn(false, 0x7f000300));

    // Positive/negative boundary: -1 word per header arithmetic.
    eq("darwin-neg1-stopped", 1, WaitStatusOps.wifStoppedOn(true, -1));
    eq("darwin-neg1-stopsig", -1, WaitStatusOps.wStopSigOn(true, -1));
    eq("linux-neg1-stopped", 0, WaitStatusOps.wifStoppedOn(false, -1));
    eq("linux-neg1-stopsig", 255, WaitStatusOps.wStopSigOn(false, -1));
    for (int p = 0; p < profiles.length; p++) {
      boolean d = profiles[p];
      eq(pname[p] + "-neg1-exited", 0, WaitStatusOps.wifExitedOn(d, -1));
      eq(pname[p] + "-neg1-signaled", 0, WaitStatusOps.wifSignaledOn(d, -1));
      eq(pname[p] + "-neg1-termsig", 0x7f, WaitStatusOps.wTermSigOn(d, -1));
      eq(pname[p] + "-neg1-core", 128, WaitStatusOps.wCoreDumpOn(d, -1));
      eq(pname[p] + "-neg1-exitstatus", 255, WaitStatusOps.wExitStatusOn(d, -1));
    }

    // Positive: the public facade delegates to the host profile.
    boolean host = WaitStatusOps.darwinFor(System.getProperty("os.name", ""));
    int[] probes = {0x300, 0x89, 0x137f, 0xffff, -1, 0x1234567f};
    for (int i = 0; i < probes.length; i++) {
      int s = probes[i];
      eq("facade-exited-" + i, WaitStatusOps.wifExitedOn(host, s), WaitStatusOps.wifExited(s));
      eq("facade-stopped-" + i, WaitStatusOps.wifStoppedOn(host, s), WaitStatusOps.wifStopped(s));
      eq("facade-stopsig-" + i, WaitStatusOps.wStopSigOn(host, s), WaitStatusOps.wStopSig(s));
    }
    check("profile-darwin", WaitStatusOps.darwinFor("Mac OS X"), "want darwin");
    check("profile-linux", !WaitStatusOps.darwinFor("Linux"), "want linux");

    // Negative: null and unpinned platforms refuse fail-closed.
    boolean nullRefused = false;
    try {
      WaitStatusOps.darwinFor(null);
    } catch (IllegalArgumentException e) {
      nullRefused = "osName must be non-null".equals(e.getMessage());
    }
    check("null-os-refused", nullRefused, "want IllegalArgumentException");
    boolean unknownRefused = false;
    try {
      WaitStatusOps.darwinFor("Windows 11");
    } catch (IllegalStateException e) {
      unknownRefused = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("unknown-os-refused", unknownRefused, "want REFUSED IllegalStateException");
    System.out.println("WaitStatusOps53Check: ok");
  }
}
