// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
/** Explicit-environment checks for PosixSpawnOps.runInteractiveProcess (slot spawn63):
 * null env inherits the guest environment; a non-null env array (empty included)
 * replaces it exactly with no host/guest inheritance; malformed arrays (no '=',
 * empty name, duplicate name, non-native pointer) refuse REFUSED before any spawn.
 * Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.SpawnEnv63Check */
public final class SpawnEnv63Check {
  private SpawnEnv63Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static final List<NativeSegment> SEGS = new ArrayList<>();
  private static void check(String n, boolean ok, String d) {
    System.out.println((ok ? "ok " : "FAIL ") + n + (ok ? "" : ": " + d));
    if (!ok) FAILURES.add(n);
  }
  private static NativeSegment seg(long bytes) {
    NativeSegment s = new NativeSegment(bytes);
    SEGS.add(s);
    return s;
  }
  private static Addr cstr(String text) {
    byte[] b = text.getBytes(StandardCharsets.UTF_8);
    NativeSegment s = seg(b.length + 1L);
    for (int i = 0; i < b.length; i++) s.setByte(i, b[i]);
    return Addr.nativeAddr(s, 0L);
  }
  private static Addr cArray(String... items) {
    NativeSegment arr = seg((items.length + 1L) * 8L);
    Addr base = Addr.nativeAddr(arr, 0L);
    for (int i = 0; i < items.length; i++) {
      NativePointerStoreOps.writeAddrOff(base, i, cstr(items[i]));
    }
    return base;
  }
  private static final class Run {
    int handle;
    int exit = -999;
    String out = "";
    int outSlot = -999;
    long failedWord = -999L;
    String refused;
  }
  private static Run run(Addr env) {
    Run r = new Run();
    NativeSegment inS = seg(4L), outS = seg(4L), errS = seg(4L), fdS = seg(8L);
    outS.setInt(0L, -999);
    try {
      r.handle = PosixSpawnOps.runInteractiveProcess(
          cArray("/usr/bin/env"), Addr.nullAddr(), env, -1L, -1L, -1L,
          Addr.nativeAddr(inS, 0L), Addr.nativeAddr(outS, 0L), Addr.nativeAddr(errS, 0L),
          Addr.nullAddr(), Addr.nullAddr(), 0L, Addr.nativeAddr(fdS, 0L));
    } catch (IllegalStateException e) {
      r.refused = e.getMessage();
    }
    r.outSlot = outS.getInt(0L);
    r.failedWord = fdS.getLong(0L);
    if (r.refused != null || r.handle <= 0) return r;
    int outFd = r.outSlot;
    NativeSegment buf = seg(128L);
    Addr bufAddr = Addr.nativeAddr(buf, 0L);
    StringBuilder sb = new StringBuilder();
    long n;
    while ((n = PosixFdOps.read(outFd, bufAddr, 128L)) > 0L) {
      for (long i = 0; i < n; i++) sb.append((char) (buf.getByte(i) & 0xff));
    }
    r.out = sb.toString();
    PosixFdOps.close(outFd);
    PosixFdOps.close(inS.getInt(0L));
    PosixFdOps.close(errS.getInt(0L));
    r.exit = DirectoryAndProcessOps.waitForProcess(r.handle);
    return r;
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    Addr guestName = Addr.staticBytes("SPAWN63_GUEST".getBytes(StandardCharsets.UTF_8));
    Addr guestVal = Addr.staticBytes("guestval".getBytes(StandardCharsets.UTF_8));
    try {
      check("guest.setenv", EnvOps.setenv(guestName, guestVal, 1L) == 0, "setenv refused");
      // Positive/inherit: null env pointer inherits guest (incl. setenv) + host PATH.
      Run inherit = run(Addr.nullAddr());
      check("inherit.guest-and-path",
          inherit.handle > 0 && inherit.exit == 0
              && inherit.out.lines().anyMatch("SPAWN63_GUEST=guestval"::equals)
              && inherit.out.lines().anyMatch(line -> line.startsWith("PATH=") && line.length() > 5),
          "h=" + inherit.handle + " exit=" + inherit.exit);
      // A shell synthesizes a default PATH on startup. Read the child
      // environment directly, and keep its contents out of failure logs.
      Run empty = run(cArray());
      check("explicit-empty.replaces",
          empty.handle > 0 && empty.exit == 0 && empty.out.isEmpty(),
          "h=" + empty.handle + " exit=" + empty.exit);
      Run custom = run(cArray("SPAWN63_MARKER=harmless", "SPAWN63_EQ=a=b", "SPAWN63_GUEST=custom"));
      check("explicit-custom.exact", custom.handle > 0 && custom.exit == 0
              && custom.out.lines().sorted().toList().equals(List.of(
                  "SPAWN63_EQ=a=b", "SPAWN63_GUEST=custom", "SPAWN63_MARKER=harmless")),
          "h=" + custom.handle + " exit=" + custom.exit);
      // Negatives: malformed explicit arrays refuse loudly, no spawn, slots untouched.
      String[][] bad = {{"NOEQUALS"}, {"=emptykey"}, {"SPAWN63_MARKER=1", "SPAWN63_MARKER=2"}};
      String[] names = {"neg.no-equals", "neg.empty-name", "neg.duplicate-name"};
      for (int i = 0; i < bad.length; i++) {
        Run b = run(cArray(bad[i]));
        check(names[i],
            b.refused != null && b.refused.contains("REFUSED") && b.handle == 0
                && b.outSlot == -999 && b.failedWord == 0L,
            "refused=" + b.refused + " h=" + b.handle + " slot=" + b.outSlot);
      }
      Run nonNative = run(Addr.pure(4242L));
      check("neg.non-native-env",
          nonNative.refused != null && nonNative.refused.contains("REFUSED")
              && nonNative.outSlot == -999,
          "refused=" + nonNative.refused);
    } finally {
      EnvOps.unsetenv(guestName);
      for (NativeSegment s : SEGS) s.close();
    }
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : "FAILURES " + FAILURES);
    if (!FAILURES.isEmpty()) System.exit(1);
  }
}
