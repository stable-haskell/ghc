# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w298-p03): RtsFlags rtsopts policy + SPT + fd ops.
Regression: T12870a/d rc=5 (REFUSED unsupported) — no -rtsopts=ignoreAll/
--rts-flag policy, so +RTS was always parsed; hs_spt_insert had no foreign
leg/helpers; openat/mkfifo/_NSGetExecutablePath fell to generic resolution.
Positive (+): ignoreAll/ignore/none/some/all modes, --rts-flag, SPT
round-trips, openat/mkfifo/executablePath, __hscore_open/write foreign
legs, hs_try_putmvar MVar wakeup. Negative (-): bad policy, +RTS under
none/some, dangling --rts-flag, null referent/path — fail closed.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.nio.file.*;
import java.util.List;
public final class W298Probe {
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++;
  }
  private interface Run { void run() throws Exception; }
  private static boolean refused(Run r) { try { r.run(); return false; } catch (Throwable e) { return true; } }
  private static Addr cstr(String s) {
    Addr a = MallocOps.malloc(s.length() + 1L);
    var seg = ((NativeSegment) a.owner).segment();
    for (int i = 0; i < s.length(); i++) seg.set(java.lang.foreign.ValueLayout.JAVA_BYTE, i, (byte) s.charAt(i));
    return a;
  }
  public static void main(String[] a) throws Exception {
    RtsFlags.resetForTest();
    List<String> p = RtsFlags.parse(List.of("-rtsopts=ignoreAll", "+RTS", "-G2", "-RTS", "arg1", "--RTS", "+RTS", "arg2"));
    check("pos-ignoreall-token", p.equals(List.of("+RTS", "-G2", "-RTS", "arg1", "--RTS", "+RTS", "arg2"))
        && RtsFlags.generations() == 2 && "ignoreAll".equals(RtsFlags.rtsoptsPolicy()));
    RtsFlags.resetForTest(); p = RtsFlags.parse(List.of("--rts-flag", "-G7", "arg"));
    check("pos-rts-flag", p.equals(List.of("arg")) && RtsFlags.generations() == 7);
    RtsFlags.resetForTest(); RtsFlags.parse(List.of("-rtsopts=ignore", "+RTS", "-G9", "-RTS", "x"));
    check("pos-ignore-mode", RtsFlags.generations() == 2 && "ignore".equals(RtsFlags.rtsoptsPolicy()));
    RtsFlags.resetForTest(); System.setProperty("ghcjvm.rts.rtsopts", "none");
    RtsFlags.applyLaunchProperties();
    check("neg-none-rts", refused(() -> RtsFlags.parse(List.of("+RTS", "-G2", "-RTS"))));
    check("neg-none-rtsflag", refused(() -> RtsFlags.parse(List.of("--rts-flag", "-G2"))));
    System.clearProperty("ghcjvm.rts.rtsopts");
    RtsFlags.resetForTest(); RtsFlags.parse(List.of("-rtsopts=some"));
    check("neg-some-cmdline", refused(() -> RtsFlags.parse(List.of("+RTS", "-G2", "-RTS"))));
    RtsFlags.resetForTest();
    check("neg-bad-policy", refused(() -> RtsFlags.parse(List.of("-rtsopts=bogus"))));
    check("neg-rtsflag-dangling", refused(() -> RtsFlags.parse(List.of("--rts-flag"))));
    check("neg-state-intact", RtsFlags.generations() == 2 && "all".equals(RtsFlags.rtsoptsPolicy()));
    long w0 = 0x1122334455667788L, w1 = -99L;
    int base = StablePtrOps.hsSptKeyCount();
    MVar ref1 = new MVar();
    StablePtrOps.hsSptInsert(w0, w1, ref1);
    check("pos-spt-roundtrip", StablePtrOps.hsSptLookup(w0, w1) == ref1
        && StablePtrOps.hsSptKeyCount() == base + 1 && StablePtrOps.hsSptLookup(w0, 7L) == null);
    check("neg-spt-null", refused(() -> StablePtrOps.hsSptInsert(w0, w1, null)));
    MVar ref2 = new MVar();
    Addr key = MallocOps.malloc(16L);
    var kseg = ((NativeSegment) key.owner).segment();
    kseg.set(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 0L, w0 + 1);
    kseg.set(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 8L, w1);
    MallocOps.invokeForeign("hs_spt_insert", "(addr,addr,void#)->[]", new Object[] {key, HeapAddrOps.fromValue(ref2)});
    Object hit = MallocOps.invokeForeign("hs_spt_lookup", "(addr,void#)->addr", new Object[] {key});
    check("pos-spt-foreign", hit instanceof Addr ha && HeapAddrOps.toValue(ha) == ref2);
    PosixFdOps.selectNativeProfile();
    Path dir = Files.createTempDirectory("w298");
    Path f = dir.resolve("f.txt"); Files.writeString(f, "hi");
    int fd = PosixFdOps.openat(-100L, cstr(f.toString()), 0L, 0L);
    check("pos-openat", fd >= 0); if (fd >= 0) PosixFdOps.close(fd);
    check("neg-openat-nullpath", refused(() -> PosixFdOps.openat(-100L, null, 0L, 0L)));
    Path fifo = dir.resolve("p1");
    int frc = PosixFdOps.mkfifo(cstr(fifo.toString()), 384L);
    check("pos-mkfifo", frc == 0 && Files.exists(fifo) && PosixFdOps.mkfifo(cstr(fifo.toString()), 384L) == -1);
    Object ofd = MallocOps.invokeForeign("__hscore_open", "(addr,int32,word32,void#)->int32", new Object[] {cstr(f.toString()), 0L, 0L});
    check("pos-hscore-open", ofd instanceof Number n && n.longValue() >= 0);
    if (ofd instanceof Number n) PosixFdOps.close(n.longValue());
    Object wfd = MallocOps.invokeForeign("openat", "(int32,addr,int32,word32,void#)->int32", new Object[] {-100L, cstr(f.toString()), 0L, 0L});
    check("pos-openat-foreign", wfd instanceof Number n2 && n2.longValue() >= 0);
    if (wfd instanceof Number n2) PosixFdOps.close(n2.longValue());
    Path out = dir.resolve("out.txt");
    int w = PosixFdOps.open(cstr(out.toString()), 1L | 64L | 512L, 384L);
    Addr payload = cstr("w298payload");
    Object wrote = MallocOps.invokeForeign("write", "(int32,addr,word64,void#)->int64", new Object[] {(long) w, payload, 11L});
    if (w >= 0) PosixFdOps.close(w);
    check("pos-write-foreign", wrote instanceof Number n3 && n3.longValue() == 11L
        && Files.readString(out).equals("w298payload"));
    Addr ebuf = MallocOps.malloc(4096L), esz = MallocOps.malloc(4L);
    ((NativeSegment) esz.owner).segment().set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, 4096);
    int erc = refused(() -> PosixFdOps.executablePath(ebuf, esz)) ? -99 : PosixFdOps.executablePath(ebuf, esz);
    boolean mac = System.getProperty("os.name", "").toLowerCase().contains("mac");
    byte b0 = ((NativeSegment) ebuf.owner).segment().get(java.lang.foreign.ValueLayout.JAVA_BYTE, 0L);
    check("pos-execpath", mac ? (erc == 0 && b0 == (byte) '/') : erc == -99);
    Addr tinySz = MallocOps.malloc(4L);
    ((NativeSegment) tinySz.owner).segment().set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, 4);
    int trc = mac ? PosixFdOps.executablePath(MallocOps.malloc(4L), tinySz) : -99;
    int need = ((NativeSegment) tinySz.owner).segment().get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L);
    check("neg-execpath-tiny", mac ? (trc == -1 && need > 4) : trc == -99);
    MVar mv = new MVar();
    MallocOps.hsTryPutMvarUpcall(0, ((StableTable.StablePtr) StablePtrOps.make(mv)).id);
    Fiber fib = new Fiber(1_000_000L, 256, false);
    check("pos-tryputmvar-wake", mv.tryReadSyncFast(fib) != null);
    if (failures != 0) { System.out.println("w298-probe FAIL " + failures); System.exit(1); }
    System.out.println("w298-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W298Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W298RtsFdSptFlagsTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "RtsFlags.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W298Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W298Probe.java"], classpath=[RTS], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS}")
  def test_positive(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("w298-probe PASS", p.stdout)
  def test_negative(self):
    p = self._probe()
    for leg in ("neg-none-rts", "neg-none-rtsflag", "neg-some-cmdline", "neg-bad-policy", "neg-rtsflag-dangling", "neg-state-intact", "neg-spt-null", "neg-openat-nullpath", "neg-execpath-tiny"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression_sources(self):
    for name, sigs in (("RtsFlags.java", ("ignoreAll", "--rts-flag", "rtsoptsPolicy")),
                       ("StablePtrOps.java", ("hsSptKeyCount", "hsSptLookup", "hsSptInsert")),
                       ("PosixFdOps.java", ("openat", "mkfifo", "executablePath")),
                       ("MallocOps.java", ("hs_spt_insert", "_NSGetExecutablePath"))):
      src = (SRC / name).read_text(encoding="utf-8")
      for sig in sigs: self.assertIn(sig, src, name)
if __name__ == "__main__": unittest.main()
