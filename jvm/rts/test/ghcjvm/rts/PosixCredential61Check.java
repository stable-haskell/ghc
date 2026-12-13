// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
/** Pure-refusal triad for PosixCredentialOps (credentials61): regression =
 * setter legs bind only on the explicit pinned LP64 profile; positive =
 * pure profile/id validation accepts the word32 lane; negative =
 * out-of-lane ids, bad group spans and non-native lists refuse before
 * any binding/downcall. No case here changes any credential. */
public final class PosixCredential61Check {
  private PosixCredential61Check() {}
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try {
      body.run();
    } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"), msg);
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal, call succeeded");
  }
  public static void main(String[] args) {
    expectRefuse("pure credential access", PosixCredentialOps::allBound);
    PosixFdOps.selectNativeProfile();
    check(PosixCredentialOps.allBound(), "native credential API bound");
    // (+) positive: explicit profile probes and the word32 id lane.
    check(PosixCredentialOps.profileFor("Mac OS X", "aarch64").equals("darwin64"), "darwin64");
    check(PosixCredentialOps.profileFor("Linux", "x86_64").equals("linux64"), "linux64");
    check(PosixCredentialOps.checkedId(0L, "setuid", "uid") == 0, "uid 0");
    check(PosixCredentialOps.checkedId(501L, "setgid", "gid") == 501, "gid 501");
    check(PosixCredentialOps.checkedId(0xFFFF_FFFFL, "seteuid", "euid") == -1, "-1 sentinel bits");
    // (-) profile refusals: null, foreign OS, non-LP64 arch.
    expectRefuse("null profile", () -> PosixCredentialOps.profileFor(null, "x86_64"));
    expectRefuse("windows profile", () -> PosixCredentialOps.profileFor("Windows 11", "amd64"));
    expectRefuse("32-bit profile", () -> PosixCredentialOps.profileFor("Linux", "i386"));
    // (-) regression/negative: out-of-lane ids refuse at the seams and at
    // the public legs, before binding (final54 BIND shapes stay closed).
    expectRefuse("negative id", () -> PosixCredentialOps.checkedId(-1L, "setuid", "uid"));
    expectRefuse("2^32 id", () -> PosixCredentialOps.checkedId(0x1_0000_0000L, "setegid", "egid"));
    expectRefuse("setuid(-1)", () -> PosixCredentialOps.setuid(-1L));
    expectRefuse("setgid(2^32)", () -> PosixCredentialOps.setgid(0x1_0000_0000L));
    expectRefuse("seteuid(-2)", () -> PosixCredentialOps.seteuid(-2L));
    expectRefuse("setegid(-1)", () -> PosixCredentialOps.setegid(-1L));
    // (-) setgroups span discipline, all refused before any downcall.
    expectRefuse("negative size", () -> PosixCredentialOps.setgroups(-1, Addr.nullAddr()));
    expectRefuse("pure list", () -> PosixCredentialOps.setgroups(1, Addr.nullAddr()));
    expectRefuse("null list", () -> PosixCredentialOps.setgroups(1, null));
    NativeSegment shortSeg = new NativeSegment(4L);
    try {
      Addr base = shortSeg.addr(0L);
      expectRefuse("short span", () -> PosixCredentialOps.setgroups(2, base));
      check(shortSeg.byteSize() == 4L, "short segment intact");
    } finally {
      shortSeg.close();
    }
    NativeSegment misaligned = new NativeSegment(8L);
    try {
      Addr off = misaligned.addr(1L);
      expectRefuse("misaligned list", () -> PosixCredentialOps.setgroups(1, off));
    } finally {
      misaligned.close();
    }
    NativeSegment closed = new NativeSegment(4L);
    Addr closedAddr = closed.addr(0L);
    closed.close();
    expectRefuse("closed owner", () -> PosixCredentialOps.setgroups(1, closedAddr));
    System.out.println("PosixCredential61Check: PASS (regression + positive + negative)");
  }
}
