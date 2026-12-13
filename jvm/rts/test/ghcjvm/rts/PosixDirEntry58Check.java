// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.HashMap;
import java.util.Map;
/** Native directory iteration, copied entry lifetime, EOF and invalid handles. */
public final class PosixDirEntry58Check {
  private PosixDirEntry58Check() {}
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try {
      body.run();
    } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"), msg + ": REFUSED expected");
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal, call succeeded");
  }
  private static final class PathSeg implements AutoCloseable {
    final NativeSegment seg;
    final Addr addr;
    PathSeg(String text) {
      byte[] bytes = text.getBytes(StandardCharsets.UTF_8);
      seg = new NativeSegment(bytes.length + 1L);
      for (int i = 0; i < bytes.length; i++) seg.setByte(i, bytes[i]);
      seg.setByte(bytes.length, (byte) 0);
      addr = seg.addr(0L);
    }
    @Override public void close() { seg.close(); }
  }
  private static String readName(Addr entry) {
    Addr name = PosixDirOps.dName(entry);
    NativeSegment seg = (NativeSegment) name.owner;
    StringBuilder sb = new StringBuilder();
    for (long i = name.token; ; i++) {
      byte b = seg.getByte(i);
      if (b == 0) break;
      sb.append((char) (b & 0xff));
    }
    return sb.toString();
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    Path dir = Files.createTempDirectory("posixdir58");
    try {
      Files.createFile(dir.resolve("entry.txt"));
      Files.createDirectory(dir.resolve("sub"));
      Files.createSymbolicLink(dir.resolve("link"), dir.resolve("entry.txt"));
      runTriad(dir);
      System.out.println("PosixDirEntry58Check: PASS (regression + positive + negative)");
    } finally {
      deleteTree(dir);
    }
  }
  private static void runTriad(Path dir) {
    check(PosixDirOps.liveStreamCountForTest() == 0 && PosixDirOps.liveDirentCountForTest() == 0, "no live state at start");
    Addr d;
    NativeSegment outSeg = new NativeSegment(8L);
    try (PathSeg p = new PathSeg(dir.toString())) {
      d = PosixDirOps.opendir(p.addr);
      check(d.profile() == Addr.Profile.NATIVE, "opendir returns native handle");
    }
    Map<String, Integer> types = new HashMap<>();
    Addr held = null;
    String heldName = null;
    int eof = System.getProperty("os.name").startsWith("Linux") ? -1 : 0;
    for (;;) {
      DeviceErrno.set(0);
      int rc = PosixDirOps.readdir(d, outSeg.addr(0L));
      Addr entry = outSeg.addr(0L).readAddrOff(0L);
      check(rc == (entry == Addr.nullAddr() ? eof : 0), "pinned readdir status");
      if (entry == Addr.nullAddr()) break;
      String name = readName(entry);
      types.put(name, PosixDirOps.dType(entry));
      if (held == null) { held = entry; heldName = name; } else { PosixDirOps.freeDirent(entry); }
      check(PosixDirOps.liveDirentCountForTest() == 1, "one live dirent in flight");
    }
    check(types.size() == 5, "five entries incl. dot/dotdot, got " + types.keySet());
    check(types.get(".") == 4 && types.get("..") == 4, "dot entries are DT_DIR");
    check(types.get("sub") == 4, "sub is DT_DIR, got " + types.get("sub"));
    check(types.get("entry.txt") == 8, "entry.txt is DT_REG");
    check(types.get("link") == 10, "link is DT_LNK (no follow)");
    final Addr firstEntry = held;
    check(readName(held).equals(heldName), "copied record survives later readdir calls");
    DeviceErrno.set(0);
    check(PosixDirOps.readdir(d, outSeg.addr(0L)) == eof, "native EOF return");
    check(outSeg.addr(0L).readAddrOff(0L) == Addr.nullAddr(), "EOF installs null cell");
    check(DeviceErrno.get() == 0, "EOF preserves reset errno");
    expectRefuse("dName token drift", () -> PosixDirOps.dName(firstEntry.plus(1L)));
    PosixDirOps.freeDirent(held);
    check(PosixDirOps.liveDirentCountForTest() == 0, "all dirents freed");
    DeviceErrno.set(4242);
    expectRefuse("double freeDirent", () -> PosixDirOps.freeDirent(firstEntry));
    expectRefuse("dName after free", () -> PosixDirOps.dName(firstEntry));
    expectRefuse("dType after free", () -> PosixDirOps.dType(firstEntry));
    check(DeviceErrno.get() == 4242, "stale refusals preserve errno");
    PosixDirOps.freeDirent(Addr.nullAddr()); // free(NULL) no-op per HsUnix.c
    NativeSegment shortSeg = new NativeSegment(4L);
    NativeSegment fakeDir = new NativeSegment(8L);
    try {
      expectRefuse("short output cell", () -> PosixDirOps.readdir(d, shortSeg.addr(0L)));
      expectRefuse("drifted output cell", () -> PosixDirOps.readdir(d, outSeg.addr(4L)));
      expectRefuse("null output cell", () -> PosixDirOps.readdir(d, null));
      expectRefuse("null dir handle", () -> PosixDirOps.readdir(null, outSeg.addr(0L)));
      expectRefuse("fabricated dir handle", () -> PosixDirOps.readdir(fakeDir.addr(0L), outSeg.addr(0L)));
      expectRefuse("wrong-owner dName (stream envelope)", () -> PosixDirOps.dName(d));
      expectRefuse("wrong-owner dType (fake segment)", () -> PosixDirOps.dType(fakeDir.addr(0L)));
      expectRefuse("wrong-owner freeDirent (fake)", () -> PosixDirOps.freeDirent(fakeDir.addr(0L)));
      expectRefuse("null entry dName", () -> PosixDirOps.dName(null));
    } finally {
      shortSeg.close();
      fakeDir.close();
    }
    check(DeviceErrno.get() == 4242, "all refusals preserve errno");
    check(PosixDirOps.liveDirentCountForTest() == 0, "refusals register no dirents");
    PosixDirOps.rewinddir(d);
    DeviceErrno.set(0);
    check(PosixDirOps.readdir(d, outSeg.addr(0L)) == 0, "readdir before close returns 0");
    Addr live = outSeg.addr(0L).readAddrOff(0L);
    check(live != Addr.nullAddr(), "entry present before close");
    check(PosixDirOps.closedir(d) == 0, "closedir returns 0");
    check(PosixDirOps.liveDirentCountForTest() == 0, "closedir invalidates live dirents");
    check(PosixDirOps.liveStreamCountForTest() == 0, "no live streams after close");
    DeviceErrno.set(4242);
    expectRefuse("readdir after closedir", () -> PosixDirOps.readdir(d, outSeg.addr(0L)));
    expectRefuse("dName after stream close", () -> PosixDirOps.dName(live));
    expectRefuse("dType after stream close", () -> PosixDirOps.dType(live));
    expectRefuse("freeDirent after stream close", () -> PosixDirOps.freeDirent(live));
    expectRefuse("double closedir", () -> PosixDirOps.closedir(d));
    check(DeviceErrno.get() == 4242, "closed-stream refusals preserve errno");
    outSeg.close();
    check(PosixDirOps.liveStreamCountForTest() == 0 && PosixDirOps.liveDirentCountForTest() == 0, "no live state at end");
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
