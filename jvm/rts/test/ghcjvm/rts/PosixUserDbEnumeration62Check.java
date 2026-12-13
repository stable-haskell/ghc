// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
/** Triad for PosixUserDbOps enumeration legs (dbiter62): regression EOF
 * reads 0/nullAddr and set* rewinds; positive real passwd/group snapshots
 * fully registered (no record bytes printed); negative null-fiber facades
 * and pre-run release fail closed / stay idempotent. Writes nothing. */
public final class PosixUserDbEnumeration62Check {
  private PosixUserDbEnumeration62Check() {}
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static PosixUserDbOps.IterJob getJob(boolean passwd) {
    return new PosixUserDbOps.IterJob(passwd, passwd ? "getpwentSafe" : "getgrentSafe");
  }
  private static long voidRun(boolean passwd, boolean starter) {
    return new PosixUserDbOps.VoidIterJob(passwd, starter,
        (passwd ? (starter ? "setpwentSafe" : "endpwentSafe")
                : (starter ? "setgrentSafe" : "endgrentSafe"))).run();
  }
  /** True when the C string at segOff is NUL-terminated inside the segment. */
  private static boolean terminated(NativeSegment seg, long segOff) {
    long size = seg.byteSize();
    if (segOff < 0 || segOff >= size) return false;
    for (long i = segOff; i < size; i++) {
      if (seg.getByte(i) == 0) return true;
    }
    return false;
  }
  /** Registered pointer target offset in the same segment, or -1 for NULL. */
  private static long targetOff(NativeSegment seg, long fieldOff) {
    long bits = seg.getLong(fieldOff);
    return bits == 0L ? -1L : bits - seg.baseAddress();
  }
  private static void checkPasswdSnapshot(Addr a) {
    check(a != null && a.profile() == Addr.Profile.NATIVE && a.token == 0L,
        "passwd snapshot token-0 native");
    NativeSegment seg = (NativeSegment) a.owner;
    check(!seg.isClosed() && seg.byteSize() >= PosixUserDbOps.PASSWD_SIZE,
        "passwd snapshot owned span");
    check(targetOff(seg, 0L) >= 0 && terminated(seg, targetOff(seg, 0L)),
        "pw_name registered and terminated");
    for (long f : new long[] {8L, 24L, 32L, 40L}) {
      long t = targetOff(seg, f);
      check(t == -1L || terminated(seg, t), "passwd char* field +" + f + " sound");
    }
    seg.getInt(16L);
    seg.getInt(20L);
  }
  private static void checkGroupSnapshot(Addr a) {
    check(a != null && a.profile() == Addr.Profile.NATIVE && a.token == 0L,
        "group snapshot token-0 native");
    NativeSegment seg = (NativeSegment) a.owner;
    check(!seg.isClosed() && seg.byteSize() >= PosixUserDbOps.GROUP_SIZE,
        "group snapshot owned span");
    long nameT = targetOff(seg, 0L);
    check(nameT >= 0 && terminated(seg, nameT), "gr_name registered and terminated");
    long pwT = targetOff(seg, 8L);
    check(pwT == -1L || terminated(seg, pwT), "gr_passwd sound");
    long memT = targetOff(seg, 24L);
    if (memT >= 0) {
      boolean done = false;
      for (int i = 0; i < 4096 && !done; i++) {
        long elem = targetOff(seg, memT + (long) i * 8L);
        if (elem == -1L) {
          done = true;
        } else {
          check(elem >= 0 && terminated(seg, elem), "gr_mem member terminated");
        }
      }
      check(done, "gr_mem NULL-terminated");
    }
    seg.getInt(16L);
  }
  public static void main(String[] args) {
    PosixFdOps.selectNativeProfile();
    // Regression + positive: passwd enumeration ends at EOF (0/nullAddr),
    // every snapshot sound, retention capped, end* invalidates.
    check(voidRun(true, true) == 0L, "setpwent returns 0");
    int firstUid = Integer.MIN_VALUE;
    int count = 0;
    NativeSegment lastSeg = null;
    for (int guard = 0; guard < 100000; guard++) {
      PosixUserDbOps.IterJob job = getJob(true);
      long rc = job.run();
      check(rc == 0L, "getpwent rc 0 incl EOF");
      Addr a = job.resultAddr();
      if (a == Addr.nullAddr() || a.profile() == Addr.Profile.PURE) break;
      checkPasswdSnapshot(a);
      if (count == 0) firstUid = ((NativeSegment) a.owner).getInt(16L);
      lastSeg = (NativeSegment) a.owner;
      count++;
      check(guard < 99999, "getpwent terminates");
    }
    check(count >= 1, "at least one passwd entry enumerated");
    check(PosixUserDbOps.retainedSnapshotCountForTest(true) == Math.min(count, 16),
        "passwd retention capped at 16");
    check(voidRun(true, false) == 0L, "endpwent returns 0");
    check(PosixUserDbOps.retainedSnapshotCountForTest(true) == 0,
        "endpwent invalidates retained snapshots");
    check(lastSeg == null || lastSeg.isClosed(), "invalidated snapshot closed");
    // Regression: setpwent rewinds to the same first entry (uid bits only).
    check(voidRun(true, true) == 0L, "setpwent rewind returns 0");
    PosixUserDbOps.IterJob again = getJob(true);
    check(again.run() == 0L && again.resultAddr().profile() == Addr.Profile.NATIVE,
        "rewound getpwent yields an entry");
    check(((NativeSegment) again.resultAddr().owner).getInt(16L) == firstUid,
        "rewind reproduces first entry uid bits");
    check(voidRun(true, false) == 0L, "endpwent after rewind");
    // Positive: group enumeration, first snapshot deep-checked, EOF clean.
    check(voidRun(false, true) == 0L, "setgrent returns 0");
    int gcount = 0;
    for (int guard = 0; guard < 100000; guard++) {
      PosixUserDbOps.IterJob job = getJob(false);
      check(job.run() == 0L, "getgrent rc 0 incl EOF");
      Addr a = job.resultAddr();
      if (a.profile() == Addr.Profile.PURE) break;
      if (gcount == 0) checkGroupSnapshot(a);
      gcount++;
      check(guard < 99999, "getgrent terminates");
    }
    check(gcount >= 1, "at least one group entry enumerated");
    check(voidRun(false, false) == 0L, "endgrent returns 0");
    check(PosixUserDbOps.retainedSnapshotCountForTest(false) == 0,
        "endgrent invalidates retained snapshots");
    // Negative: null-fiber facades refuse loudly; pre-run release idempotent.
    boolean npe = false;
    try {
      PosixUserDbOps.getpwentSafe(null);
    } catch (NullPointerException e) {
      npe = true;
    }
    check(npe, "getpwentSafe(null fiber) refuses");
    boolean npe2 = false;
    try {
      PosixUserDbOps.endgrentSafe(null);
    } catch (NullPointerException e) {
      npe2 = true;
    }
    check(npe2, "endgrentSafe(null fiber) refuses");
    PosixUserDbOps.IterJob idle = getJob(true);
    idle.release();
    idle.release();
    check(PosixUserDbOps.retainedSnapshotCountForTest(true) == 0,
        "pre-run release retains nothing");
    System.out.println("PosixUserDbEnumeration62Check: PASS (regression + positive + negative)");
  }
}
