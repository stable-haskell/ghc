# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w299-p08): RTS bad-exit-code (5/4/2) clusters.
Regression: valid pinned +RTS shapes refused as unsupported (Main exit 2 /
JarMain exit 5): stack002 `-K32m -k4m`, stack003 `-kc1k -kb100`, `-T/-S`,
bare `-H`, `-I0/-Iw`, `-n/-AL/-Mgrace`, `-xr0.125T`, `-C/-V/-i`, `-maxN`,
`-q*`, `-F/-m/-g1/-w/-Z/-e/-R/-L`, `-P/-Pa`, `-xn/-xb/-xm`, `-ol`, long
`--*` flags; bracketed GHCRTS double-wrapped. T12870b/c (-rtsopts=none/
some) expect EXIT_FAILURE=1; lanes mapped refusal to 5/2. Fix: decode+
record pinned shapes fail-closed, parse bracketed GHCRTS as-is, exit 1
from a launcher lane on policy refusal (exception in-process). Exit-4
guards: unaligned scalar Addr/ByteArray round-trips (already sound);
pointer-typed unaligned stays refused by frozen F-A2 contract.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.util.List;
public final class W299Probe {
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++;
  }
  private static boolean refused(Runnable r) {
    try { r.run(); return false; } catch (Throwable e) { return true; }
  }
  private static boolean accepted(String... toks) {
    RtsFlags.resetForTest();
    try { return RtsFlags.parse(List.of(toks)).isEmpty(); }
    catch (Throwable e) { System.out.println("refused " + e.getMessage()); return false; }
  }
  private static boolean policyRefused(String mode) {
    RtsFlags.resetForTest(); System.setProperty("ghcjvm.rts.rtsopts", mode);
    boolean ok;
    try { RtsFlags.applyLaunchProperties(); RtsFlags.parse(List.of("+RTS", "-G2", "-RTS")); ok = false; }
    catch (IllegalStateException e) { ok = e.getMessage().contains("not allowed"); }
    System.clearProperty("ghcjvm.rts.rtsopts"); RtsFlags.resetForTest();
    return ok;
  }
  public static void main(String[] a) {
    check("reg-stack002", accepted("+RTS", "-K32m", "-k4m", "-RTS")
        && RtsFlags.initialStkBytes() == (4L << 20) && RtsFlags.stackSizeBytes() == (32L << 20));
    check("reg-stack003", accepted("+RTS", "-kc1k", "-kb100", "-K96m", "-RTS")
        && RtsFlags.stkChunkBytes() == 1024 && RtsFlags.stkChunkBufferBytes() == 100);
    check("pos-ki-k8", accepted("+RTS", "-ki512", "-k8", "-RTS") && RtsFlags.initialStkBytes() == 8);
    check("pos-stats", accepted("+RTS", "-T", "-RTS") && RtsFlags.gcStatsMode() == 1);
    check("pos-sSfile", accepted("+RTS", "-sfoo", "-RTS") && RtsFlags.gcStatsMode() == 3
        && accepted("+RTS", "-Sbar", "-RTS") && RtsFlags.gcStatsMode() == 2);
    check("pos-I0", accepted("+RTS", "-I0", "-RTS") && RtsFlags.idleGcDisabled());
    check("pos-Iw-H", accepted("+RTS", "-Iw0.25", "-H", "-RTS") && RtsFlags.heapSizeAuto());
    check("pos-nursery-large", accepted("+RTS", "-n32k", "-AL1m", "-Mgrace=1m", "-RTS")
        && RtsFlags.nurseryChunkBytes() == 32768 && RtsFlags.largeAllocBytes() == (1L << 20)
        && RtsFlags.maxHeapGraceBytes() == (1L << 20));
    check("pos-xr", accepted("+RTS", "-xr0.125T", "-RTS") && RtsFlags.addressSpaceBytes() == (1L << 37));
    check("pos-long", accepted("+RTS", "--machine-readable", "--eventlog-flush-interval=1", "-RTS"));
    check("pos-intervals", accepted("+RTS", "-C0.01", "-V", "-i0.5", "-RTS") && RtsFlags.ctxtSwitchSecs() == 0.01);
    check("pos-maxn-q", accepted("+RTS", "-maxN3", "-qg", "-qb2", "-qn3", "-qa", "-RTS")
        && RtsFlags.capabilities() >= 1 && RtsFlags.capabilities() <= Runtime.getRuntime().availableProcessors());
    check("pos-misc", accepted("+RTS", "-F1.5", "-Fd0.5", "-m50", "-g1", "-w", "-Z", "-e4",
        "-R1.5", "-L2.5", "-P", "-Pa", "-xn", "-olx.log", "-xb10", "-xm", "-RTS")
        && RtsFlags.maxLocalSparks() == 4 && "x.log".equals(RtsFlags.eventlogFile()));
    RtsFlags.resetForTest(); RtsFlags.applyEnv("+RTS -G7 -RTS");
    check("pos-ghcrts-brackets", RtsFlags.generations() == 7);
    ByteArray ba = ByteArrayOps.newPinnedByteArray(64);
    ByteArrayOps.writeAsWord64(ba, 3, 0x1122334455667788L);
    check("pos-ba-unaligned64", ByteArrayOps.asWord64(ba, 3) == 0x1122334455667788L);
    Addr addr = ByteArrayOps.mutableByteArrayContents(ba);
    addr.writeInt32OffAt(9, 0x01020304L);
    addr.writeInt64OffAt(13, -42L);
    check("pos-addr-unaligned", addr.readInt32OffAt(9) == 0x01020304L
        && Addr.readInt64OffAt(addr.owner, addr.token, 13) == -42L);
    check("neg-offaddr-ptr-unaligned", refused(() -> OffAddrPointerOps.readAddrOffAt(addr, 1)));
    RtsFlags.resetForTest();
    for (String bad : List.of("-kfoo", "-kc", "-Cxyz", "-q", "-maxN0", "-m101", "-ol", "-xbzz",
        "--bogus-long", "--io-manager=bogus")) {
      check("neg" + bad, refused(() -> RtsFlags.parse(List.of("+RTS", bad, "-RTS"))));
    }
    check("neg-policy-none", policyRefused("none"));
    check("neg-policy-some", policyRefused("some"));
    check("neg-state-intact", RtsFlags.generations() == 2 && !RtsFlags.idleGcDisabled());
    if (failures != 0) { System.out.println("w299-probe FAIL " + failures); System.exit(1); }
    System.out.println("w299-probe PASS");
  }
}
"""
LAUNCHER = r"""
package ghcjvm.rts;
import java.util.List;
public final class Main {
  public static void main(String[] a) {
    RtsFlags.resetForTest();
    System.setProperty("ghcjvm.rts.rtsopts", a[0]);
    RtsFlags.applyLaunchProperties();
    RtsFlags.parse(List.of("+RTS", "-G2", "-RTS"));
    System.out.println("NO-EXIT");
  }
}
"""
def _run(cp: str, cls: str, *args: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, cls, *args],
                        cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W299RtsExitAddrTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "RtsFlags.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); w = Path(cls._tmp.name)
    (w / "W299Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([w / "W299Probe.java"], classpath=[RTS_CLASSES], cache_root=w / "cache")
    (w / "ghcjvm" / "rts").mkdir(parents=True)
    (w / "ghcjvm" / "rts" / "Main.java").write_text(LAUNCHER, encoding="utf-8")
    cls.launcher_dir = cached_javac([w / "ghcjvm" / "rts" / "Main.java"], classpath=[RTS_CLASSES], cache_root=w / "cache2")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}", "ghcjvm.rts.W299Probe")
  def test_positive_and_regression_shapes(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("w299-probe PASS", p.stdout)
    for leg in ("reg-stack002", "reg-stack003", "pos-ki-k8", "pos-ghcrts-brackets", "pos-ba-unaligned64", "pos-addr-unaligned"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe()
    for leg in ("neg-kfoo", "neg-kc", "neg-Cxyz", "neg-q", "neg-maxN0", "neg-m101", "neg-ol",
                "neg-xbzz", "neg--bogus-long", "neg--io-manager=bogus", "neg-policy-none",
                "neg-policy-some", "neg-offaddr-ptr-unaligned", "neg-state-intact"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression_policy_exit1(self):
    cp = f"{self.launcher_dir}{os.pathsep}{RTS_CLASSES}"
    for mode in ("none", "some"):
      p = _run(cp, "ghcjvm.rts.Main", mode)
      self.assertEqual(p.returncode, 1, mode + p.stdout + p.stderr)
      self.assertIn("not allowed", p.stderr)
    p = _run(cp, "ghcjvm.rts.Main", "all")
    self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("NO-EXIT", p.stdout)
if __name__ == "__main__": unittest.main()
