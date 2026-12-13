// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
/** Temp-only PosixTempOps triad (temp59): regression pinned wrappers were
 * refused; positive real mkstemp/mkstemps/mkdtemp mutation in own temp dir;
 * negative bad templates refuse pre-downcall, missing parent publishes ENOENT. */
public final class PosixTemp59Check {
  private PosixTemp59Check() {}
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try { body.run(); } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"), msg + ": REFUSED");
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal");
  }
  private static NativeSegment segOf(String text) {
    byte[] b = text.getBytes(StandardCharsets.UTF_8);
    NativeSegment s = new NativeSegment(b.length + 1L);
    for (int i = 0; i < b.length; i++) s.setByte(i, b[i]);
    s.setByte(b.length, (byte) 0);
    return s;
  }
  private static String textOf(NativeSegment s) {
    StringBuilder sb = new StringBuilder();
    for (long i = 0; i < s.byteSize(); i++) {
      byte b = s.getByte(i);
      if (b == 0) return sb.toString();
      sb.append((char) b);
    }
    throw new AssertionError("FAIL: no NUL in mutated template");
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    check(PosixTempOps.allBound(), "all three symbols bind");
    Path dir = Files.createTempDirectory("posixtemp59");
    try { run(dir); System.out.println("PosixTemp59Check: PASS (regression + positive + negative)"); }
    finally { deleteTree(dir); }
  }
  private static void run(Path dir) throws Exception {
    String root = dir.toString();
    // ---- Positive/regression: mkstemp creates a unique mutated file.
    String made1; String made2;
    try (NativeSegment s = segOf(root + "/regXXXXXX")) {
      DeviceErrno.set(4242);
      int fd = PosixTempOps.mkstemp(s.addr(0L));
      check(fd >= 0, "mkstemp fd>=0, got " + fd);
      check(DeviceErrno.get() == 4242, "successful mkstemp preserves errno");
      made1 = textOf(s);
      check(made1.startsWith(root + "/reg") && made1.length() == root.length() + 10, "mutated name shape");
      check(!made1.contains("XXXXXX") && Files.isRegularFile(Path.of(made1)), "created file exists");
      check(PosixFdOps.close(fd) == 0, "close mkstemp fd");
    }
    try (NativeSegment s = segOf(root + "/regXXXXXX")) {
      int fd = PosixTempOps.mkstemp(s.addr(0L));
      check(fd >= 0, "second mkstemp fd>=0");
      made2 = textOf(s);
      check(PosixFdOps.close(fd) == 0, "close second fd");
    }
    check(!made1.equals(made2), "mkstemp names are unique");
    // ---- Positive: mkstemps keeps the suffix after the replaced XXXXXX.
    try (NativeSegment s = segOf(root + "/sufXXXXXX.tmp")) {
      int fd = PosixTempOps.mkstemps(s.addr(0L), 4L);
      check(fd >= 0, "mkstemps fd>=0");
      String made = textOf(s);
      check(made.endsWith(".tmp") && !made.contains("XXXXXX"), "suffix preserved: " + made);
      check(Files.isRegularFile(Path.of(made)), "mkstemps file exists");
      check(PosixFdOps.close(fd) == 0, "close mkstemps fd");
    }
    // ---- Positive: mkdtemp returns the caller's Addr; dir exists mutated.
    try (NativeSegment s = segOf(root + "/dXXXXXX")) {
      Addr tpl = s.addr(0L);
      DeviceErrno.set(4242);
      Addr made = PosixTempOps.mkdtemp(tpl);
      check(made == tpl, "mkdtemp returns the template Addr");
      check(DeviceErrno.get() == 4242, "successful mkdtemp preserves errno");
      String name = textOf(s);
      check(!name.contains("XXXXXX") && Files.isDirectory(Path.of(name)), "created dir exists");
    }
    // ---- Negative: missing parent publishes ENOENT (sentinels, no throw).
    try (NativeSegment s = segOf(root + "/missing/tXXXXXX")) {
      check(PosixTempOps.mkstemp(s.addr(0L)) == -1, "mkstemp missing parent -1");
      check(DeviceErrno.get() == 2, "mkstemp missing parent ENOENT, got " + DeviceErrno.get());
    }
    try (NativeSegment s = segOf(root + "/missing/tXXXXXX")) {
      check(PosixTempOps.mkdtemp(s.addr(0L)) == Addr.nullAddr(), "mkdtemp missing parent null");
      check(DeviceErrno.get() == 2, "mkdtemp missing parent ENOENT");
    }
    // ---- Negative: malformed templates refuse pre-downcall, errno untouched.
    DeviceErrno.set(4242);
    expectRefuse("mkstemp null", () -> PosixTempOps.mkstemp(null));
    expectRefuse("mkstemp nullAddr", () -> PosixTempOps.mkstemp(Addr.nullAddr()));
    try (NativeSegment s = segOf(root + "/noXxxxxx")) {
      expectRefuse("mkstemp without XXXXXX", () -> PosixTempOps.mkstemp(s.addr(0L)));
    }
    try (NativeSegment s = segOf(root + "/shortXXXX")) {
      expectRefuse("mkstemp only four X", () -> PosixTempOps.mkstemp(s.addr(0L)));
    }
    try (NativeSegment s = new NativeSegment(4L)) {
      for (int i = 0; i < 4; i++) s.setByte(i, (byte) 'a');
      expectRefuse("mkstemp unterminated", () -> PosixTempOps.mkstemp(s.addr(0L)));
    }
    try (NativeSegment s = segOf(root + "/sufXXXXXX.tmp")) {
      expectRefuse("mkstemps negative suffix", () -> PosixTempOps.mkstemps(s.addr(0L), -1L));
      expectRefuse("mkstemps oversized suffix", () -> PosixTempOps.mkstemps(s.addr(0L), 99L));
      expectRefuse("mkstemps misplaced suffix", () -> PosixTempOps.mkstemps(s.addr(0L), 3L));
    }
    byte[] raw = (root + "/roXXXXXX\0").getBytes(StandardCharsets.UTF_8);
    NativeSegment ro2 = NativeSegment.readOnlyBytes(raw); // auto scope: never closed
    expectRefuse("mkstemp read-only template", () -> PosixTempOps.mkstemp(ro2.addr(0L)));
    check(DeviceErrno.get() == 4242, "all refusals preserve errno");
    check(!Files.exists(Path.of(root + "/noXxxxxx")), "refused mkstemp created nothing");
  }
  private static void deleteTree(Path dir) throws IOException {
    if (dir == null || !Files.exists(dir)) return;
    try (var walk = Files.walk(dir)) {
      walk.sorted(Comparator.reverseOrder()).forEach(p -> {
        try { Files.deleteIfExists(p); } catch (IOException e) {
          throw new IllegalStateException("cleanup failed for " + p, e);
        }
      });
    }
  }
}
