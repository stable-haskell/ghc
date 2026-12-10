#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w275-s3c: calloc/realloc edges, poll/kqueue
readiness + pipe EOF, missing __hscore_o_* constants + access masks."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
BUILD = ROOT / ".build/jvm"
def _bin(n):
    h = os.environ.get("JAVA_HOME", "")
    c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
def _built():
    return all((BUILD / m).is_dir() for m in ("rts", "validator"))
PROBE = r'''
package ghcjvm.rts;
import java.lang.foreign.*;
public final class W275Probe {
  static void ok(String n, boolean c) { if (!c) throw new AssertionError(n); System.out.println("PASS " + n); }
  static boolean refused(Runnable r) { try { r.run(); return false; }
    catch (IllegalStateException | IllegalArgumentException e) { return true; } }
  static byte[] bytes(Addr p, long n) { byte[] b = new byte[(int) n];
    for (long i = 0; i < n; i++) b[(int) i] = p.readInt8Off(i); return b; }
  static void fill(Addr p, long n) { for (long i = 0; i < n; i++) p.writeInt8Off(i, (byte) (0x41 + i % 26)); }
  public static void main(String[] a) {
    // (+) calloc zero-filled; realloc grow preserves prefix + zero tail, shrink preserves prefix
    Addr c = MallocOps.calloc(4, 16); fill(c, 64);
    Addr g = MallocOps.realloc(c, 256);
    boolean growOk = true; for (int i = 0; i < 64; i++) growOk &= g.readInt8Off(i) == (byte) (0x41 + i % 26);
    for (int i = 64; i < 256; i++) growOk &= g.readInt8Off(i) == 0;
    ok("+realloc-grow", growOk && ((NativeSegment) c.owner).isClosed());
    Addr s = MallocOps.realloc(g, 32);
    boolean shrOk = true; for (int i = 0; i < 32; i++) shrOk &= s.readInt8Off(i) == (byte) (0x41 + i % 26);
    ok("+realloc-shrink", shrOk); MallocOps.free(s);
    Addr z = MallocOps.calloc(0, 99); ok("+calloc-zero", ((NativeSegment) z.owner).byteSize() == 0); MallocOps.free(z);
    // (-) negative/overflow fail closed; realloc refusal leaves old segment usable
    Addr keep = MallocOps.malloc(16); fill(keep, 16);
    ok("-calloc-neg", refused(() -> MallocOps.calloc(-1, 8)));
    ok("-calloc-overflow", refused(() -> MallocOps.calloc(Long.MAX_VALUE / 2 + 1, 4)));
    ok("-realloc-negative", refused(() -> MallocOps.realloc(keep, -5)));
    ok("-realloc-negative-keeps", keep.readInt8Off(0) == 0x41 && !((NativeSegment) keep.owner).isClosed());
    ok("-realloc-interior", refused(() -> MallocOps.realloc(keep.plus(4), 8)));
    Addr dead = MallocOps.malloc(8); MallocOps.free(dead);
    ok("-realloc-closed", refused(() -> MallocOps.realloc(dead, 16)));
    ok("-malloc-negative", refused(() -> MallocOps.malloc(-1)));
    MallocOps.free(keep);
    // regression: realloc(p,0) frees and answers nullAddr
    Addr vic = MallocOps.malloc(8); Addr nul = MallocOps.realloc(vic, 0);
    ok("R-realloc-zero-frees", nul.profile() == Addr.Profile.PURE && nul.token == 0
        && ((NativeSegment) vic.owner).isClosed());
    // (+) open constants: sync family + linux-only flags + access mask
    ok("+o-sync-darwin", PosixOpenFlags.constantFor("Mac OS X", "__hscore_o_sync") == 0x80
        && PosixOpenFlags.constantFor("Mac OS X", "__hscore_o_dsync") == 0x400000
        && PosixOpenFlags.constantFor("Mac OS X", "__hscore_o_async") == 0x40);
    ok("+o-sync-linux", PosixOpenFlags.constantFor("Linux", "__hscore_o_sync") == 0x801000
        && PosixOpenFlags.constantFor("Linux", "O_DSYNC") == 0x1000
        && PosixOpenFlags.constantFor("Linux", "__hscore_o_rsync") == 0x800000
        && PosixOpenFlags.constantFor("Linux", "__hscore_o_direct") == 0x4000
        && PosixOpenFlags.constantFor("Linux", "__hscore_o_async") == 0x2000
        && PosixOpenFlags.constantFor("Linux", "__hscore_o_noatime") == 0x40000
        && PosixOpenFlags.constantFor("Linux", "__hscore_o_largefile") == 0x8000
        && PosixOpenFlags.constantFor("Linux", "__hscore_o_path") == 0x200000
        && PosixOpenFlags.constantFor("Linux", "__hscore_o_tmpfile") == 0x410000);
    ok("+o-accmode", PosixOpenFlags.O_ACCMODE == 3
        && PosixOpenFlags.constantFor("Linux", "__hscore_o_accmode") == 3
        && PosixOpenFlags.accessMode(PosixOpenFlags.O_RDWR | 0x400) == 2
        && PosixOpenFlags.accessMode(PosixOpenFlags.O_WRONLY) == 1);
    ok("+o-host", PosixOpenFlags.lookupConstant("__hscore_o_sync") == PosixOpenFlags.O_SYNC
        && PosixFdOps.oSync() == PosixOpenFlags.O_SYNC);
    // (-) platform-absent flags and unknown names fail closed
    ok("-o-direct-darwin", refused(() -> PosixOpenFlags.constantFor("Mac OS X", "__hscore_o_direct")));
    ok("-o-unknown", refused(() -> PosixOpenFlags.constantFor("Linux", "__hscore_o_bogus")));
    ok("-o-null", refused(() -> PosixOpenFlags.constantFor(null, "O_RDWR")));
    // (+) poll classification: pipe EOF is readiness, HUP alone is not data-nval
    ok("+poll-mask", DevicePoll.pollIsReady(DevicePoll.POLLIN | DevicePoll.POLLHUP, false)
        && DevicePoll.pollIsPipeEof(DevicePoll.POLLIN | DevicePoll.POLLHUP)
        && !DevicePoll.pollIsPipeEof(DevicePoll.POLLHUP)
        && DevicePoll.pollIsReady(DevicePoll.POLLOUT, true)
        && !DevicePoll.pollIsReady(DevicePoll.POLLNVAL, false)
        && DevicePoll.pollIsReady(DevicePoll.POLLERR, false));
    ok("+kevent-ready", DevicePoll.keventIsReady(DevicePoll.EVFILT_READ, (short) 0)
        && DevicePoll.keventIsEof((short) DevicePoll.EV_EOF)
        && DevicePoll.keventIsReady(DevicePoll.EVFILT_READ, (short) DevicePoll.EV_EOF));
    // regression: real poll(2) over a pipe, EOF after writer close
    PosixFdOps.selectNativeProfile();
    Addr fds = MallocOps.malloc(8), pfd = MallocOps.malloc(8);
    try { ok("R-pipe2", PosixFdOps.pipe2(fds, 0) == 0);
      MemorySegment fs = ((NativeSegment) fds.owner).segment();
      int rfd = fs.get(ValueLayout.JAVA_INT, 0), wfd = fs.get(ValueLayout.JAVA_INT, 4);
      MemorySegment ps = ((NativeSegment) pfd.owner).segment();
      ps.set(ValueLayout.JAVA_INT, 0, rfd); ps.set(ValueLayout.JAVA_SHORT, 4, (short) DevicePoll.POLLIN);
      ps.set(ValueLayout.JAVA_SHORT, 6, (short) 0);
      ok("R-poll-empty", PosixFdOps.poll(pfd, 1, 0) == 0);
      ok("-poll-bad-nfds", refused(() -> PosixFdOps.poll(pfd, -1, 0)));
      Addr one = MallocOps.malloc(1); one.writeInt8Off(0, (byte) 65);
      PosixFdOps.write(wfd, one, 1); MallocOps.free(one);
      ok("R-poll-data", PosixFdOps.poll(pfd, 1, 0) == 1
          && ps.get(ValueLayout.JAVA_SHORT, 6) == (short) DevicePoll.POLLIN);
      PosixFdOps.close(wfd);
      ok("R-poll-eof", PosixFdOps.poll(pfd, 1, 0) == 1
          && DevicePoll.pollIsPipeEof(ps.get(ValueLayout.JAVA_SHORT, 6)));
      PosixFdOps.close(rfd);
    } catch (AssertionError e) { throw e; } catch (Throwable t) { throw new AssertionError("pipe: " + t, t); } finally { MallocOps.free(fds); MallocOps.free(pfd); }
  }
}
'''
class W275Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory()
        ps = Path(cls.td.name) / "ghcjvm/rts"; ps.mkdir(parents=True)
        (ps / "W275Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("rts", "validator")]
        names = ["MallocOps.java", "PosixFdOps.java", "PosixOpenFlags.java", "DevicePoll.java"]
        srcs = [RTS / n for n in names] + [ps / "W275Probe.java"]
        fresh = cached_javac(srcs, classpath=deps, extra_flags=("-nowarn",), timeout_s=900)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
    @classmethod
    def tearDownClass(cls) -> None: cls.td.cleanup()
    def test_probe(self) -> None:
        p = subprocess.run([_bin("java"), "--enable-native-access=ALL-UNNAMED", "-cp", self.cp,
                            "ghcjvm.rts.W275Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)  # noqa: E501
        out = p.stdout + p.stderr
        for n in ("+realloc-grow", "+realloc-shrink", "+calloc-zero", "-calloc-neg",
                  "-calloc-overflow", "-realloc-negative", "-realloc-negative-keeps",
                  "-realloc-interior", "-realloc-closed", "-malloc-negative",
                  "R-realloc-zero-frees", "+o-sync-darwin", "+o-sync-linux", "+o-accmode",
                  "+o-host", "-o-direct-darwin", "-o-unknown", "-o-null", "+poll-mask",
                  "+kevent-ready", "R-pipe2", "R-poll-empty", "R-poll-data",
                  "R-poll-eof", "-poll-bad-nfds"):
            self.assertIn(f"PASS {n}", out, n + "\n" + out[-2000:])
    def test_source_pins(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, s in (("MallocOps.java", "__hscore_o_sync"), ("PosixFdOps.java", '"poll"'),
                     ("PosixFdOps.java", "nativeKevent"), ("DevicePoll.java", "keventIsReady"),
                     ("PosixOpenFlags.java", "O_ACCMODE")):
            self.assertIn(s, (RTS / f).read_text(encoding="utf-8"), f)
if __name__ == "__main__":
    unittest.main()
