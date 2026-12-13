// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/** Exercise native filesystem effects and errno inside a fresh temporary tree. */
public final class PosixPath56Check {
  private PosixPath56Check() {}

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

  /** Native Addr at seg offset 0 holding the UTF-8 bytes plus NUL. */
  private static Addr cAddr(NativeSegment seg, String s) {
    byte[] bytes = s.getBytes(StandardCharsets.UTF_8);
    var mem = seg.segment();
    for (int i = 0; i < bytes.length; i++) {
      mem.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
    mem.set(ValueLayout.JAVA_BYTE, bytes.length, (byte) 0);
    return seg.addr(0);
  }

  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    Path root = Files.createTempDirectory("posixpath56-");
    try {
      run(root);
    } finally {
      // Remove only what this check created inside its own temp tree.
      try (var walk = Files.walk(root)) {
        walk.sorted((a, b) -> b.compareTo(a)).forEach(p -> {
          try {
            Files.deleteIfExists(p);
          } catch (Exception ignored) {
            // Best-effort leaf cleanup; failures surface via checks above.
          }
        });
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posixpath56-cases " + passed);
  }

  private static void run(Path root) {
    check("native.all-bound", PosixPathOps.allBound(), "a family symbol is unbound");
    String dir = root.resolve("d1").toString();
    String dir2 = root.resolve("d2").toString();
    String link = root.resolve("ln1").toString();
    String link2 = root.resolve("ln2").toString();

    try (NativeSegment seg = new NativeSegment(4096)) {
      // Positive: mkdir creates the directory; errno preserved.
      DeviceErrno.set(DeviceErrno.EINVAL);
      check("mkdir.ok", PosixPathOps.mkdir(cAddr(seg, dir), 0755) == 0, "rc != 0");
      check("mkdir.effect", Files.isDirectory(Path.of(dir)), "no directory");
      check("mkdir.errno-preserved", DeviceErrno.get() == DeviceErrno.EINVAL,
          "errno=" + DeviceErrno.get());
      // Positive: symlink + rename effects (distinct segments per operand:
      // both cAddr writes land at offset 0 of their own segment).
      try (NativeSegment segB = new NativeSegment(4096)) {
        check("symlink.ok",
            PosixPathOps.symlink(cAddr(seg, "d1"), cAddr(segB, link)) == 0, "rc != 0");
      }
      check("symlink.effect", Files.isSymbolicLink(Path.of(link)), "no symlink");
      try (NativeSegment segB = new NativeSegment(4096)) {
        check("rename.ok",
            PosixPathOps.rename(cAddr(seg, dir), cAddr(segB, dir2)) == 0, "rc != 0");
      }
      check("rename.effect", Files.isDirectory(Path.of(dir2))
          && !Files.exists(Path.of(dir)), "rename effect missing");
      try (NativeSegment segB = new NativeSegment(4096)) {
        check("rename-link.ok",
            PosixPathOps.rename(cAddr(seg, link), cAddr(segB, link2)) == 0, "rc != 0");
      }
      check("rename-link.effect", Files.isSymbolicLink(Path.of(link2)), "no renamed link");
      check("rmdir.ok", PosixPathOps.rmdir(cAddr(seg, dir2)) == 0, "rc != 0");
      check("rmdir.effect", !Files.exists(Path.of(dir2)), "directory remains");
      // Negative: kernel failures answer -1 with errno published.
      check("rmdir.missing", PosixPathOps.rmdir(cAddr(seg, dir2)) == -1
          && DeviceErrno.get() == 2, "errno=" + DeviceErrno.get()); // ENOENT=2 both profiles
      check("mkdir.missing-parent", PosixPathOps.mkdir(cAddr(seg, dir + "/x/y"), 0755) == -1
          && DeviceErrno.get() == 2, "errno=" + DeviceErrno.get());
      // Negative: malformed addresses refuse before any downcall.
      check("mkdir.null-refused",
          refusedMessage(() -> PosixPathOps.mkdir(null, 0755)) != null, "accepted null");
      check("mkdir.pure-refused",
          refusedMessage(() -> PosixPathOps.mkdir(Addr.pure(1234), 0755)) != null,
          "accepted pure");
      check("mkdir.mode-refused",
          refusedMessage(() -> PosixPathOps.mkdir(cAddr(seg, dir), 1L << 40)) != null,
          "accepted out-of-lane mode");
      check("mkdir.word16-upper-bound",
          refusedMessage(() -> PosixPathOps.mkdir(cAddr(seg, dir), 65536)) != null,
          "accepted truncated CMode");
    } catch (Exception e) {
      if (e instanceof InterruptedException) {
        Thread.currentThread().interrupt();
      }
      check("run.no-throw", false, String.valueOf(e));
      return;
    }
    // Negative: unterminated and closed-owner addresses refuse.
    NativeSegment noNul = new NativeSegment(4);
    try {
      var mem = noNul.segment();
      for (int i = 0; i < 4; i++) {
        mem.set(ValueLayout.JAVA_BYTE, i, (byte) 'a');
      }
      check("rmdir.no-nul-refused",
          refusedMessage(() -> PosixPathOps.rmdir(noNul.addr(0))) != null, "accepted no-NUL");
    } finally {
      noNul.close();
    }
    NativeSegment closed = new NativeSegment(16);
    Addr closedAddr = closed.addr(0);
    closed.close();
    check("rmdir.closed-refused",
        refusedMessage(() -> PosixPathOps.rmdir(closedAddr)) != null, "accepted closed");
  }
}
