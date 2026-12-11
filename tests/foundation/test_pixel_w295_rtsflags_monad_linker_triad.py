# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w295-p03): rts/flags + profiling + link/monad/error.

Regression: ``+RTS -p -N2 -K1m -s -RTS`` died exit-2 (``-p``/``-N``/``-K``
unsupported in RtsFlags bracket parse, JarMain/Main never call
ProfReportEmitter); evaluated BoxedPayload thunks read unevaluated via
the raw INDIRECTION test in RtsErrorAndMonadOps.
Positive (+): T12870a/d bracket args, -N/-K/-M sizes, -s/-t files,
-p/-po/-xc arming, -h heap-prof ack, -v/-D, evaluated-thunk payload,
ProfileFrame push/pop, condy publish hit, Linker repCode.
Negative (-): -N0/-Nx, bare -K, bad size suffix (-A12x pre-fix hole),
-cNaN, dangling -po, null tokens, null ProfileFrame label, condy
null name / empty symbol, null repCode — all fail closed, state intact.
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
import java.util.List;
public final class W295Probe {
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++;
  }
  private interface Run { void run() throws Exception; }
  private static boolean refused(Run r) {
    try { r.run(); return false; } catch (Throwable e) { return true; }
  }
  public static void main(String[] a) {
    RtsFlags.resetForTest();
    List<String> p = RtsFlags.parse(List.of("+RTS", "-p", "-N2", "-K1m", "-M2097152", "-sstats.out", "-RTS", "arg1"));
    check("pos-bracket", p.equals(List.of("arg1")) && RtsFlags.capabilities() == 2
        && RtsFlags.stackSizeBytes() == (1L << 20) && RtsFlags.maxHeapSizeBytes() == 2097152L
        && "stats.out".equals(RtsFlags.statsFile()) && RtsFlags.profiling()
        && RtsSwitchPoints.isProfilingEnabled());
    RtsFlags.resetForTest();
    check("pos-reset", !RtsFlags.profiling() && !RtsSwitchPoints.isProfilingEnabled()
        && RtsFlags.capabilities() == Runtime.getRuntime().availableProcessors());
    RtsFlags.parse(List.of("+RTS", "-N", "-po", "out.prof", "-xc", "-h", "-v2", "-Ddbg.out", "-t", "-RTS"));
    check("pos-profiling", RtsFlags.capabilities() > 0 && "out.prof".equals(RtsFlags.profOutput())
        && RtsFlags.exceptionTrace() && RtsSwitchPoints.isXcEnabled() && RtsFlags.heapProfiling()
        && RtsFlags.verbosity() == 2 && "dbg.out".equals(RtsFlags.debugFile()) && "".equals(RtsFlags.timingFile()));
    RtsFlags.applyEnv("-B -N3");
    check("pos-ghcrts", RtsFlags.ringBell() && RtsFlags.capabilities() == 3);
    RtsFlags.resetForTest();
    check("neg-n0", refused(() -> RtsFlags.parse(List.of("+RTS", "-N0", "-RTS"))));
    check("neg-nx", refused(() -> RtsFlags.parse(List.of("+RTS", "-Nx", "-RTS"))));
    check("neg-kbare", refused(() -> RtsFlags.parse(List.of("+RTS", "-K", "-RTS"))));
    check("neg-size-suffix", refused(() -> RtsFlags.parse(List.of("+RTS", "-A12x", "-RTS"))));
    check("neg-cnan", refused(() -> RtsFlags.parse(List.of("+RTS", "-cNaN", "-RTS"))));
    check("neg-po-dangling", refused(() -> RtsFlags.parse(List.of("+RTS", "-po"))));
    check("neg-prof-null-elem", refused(() -> ProfReportEmitter.parseRtsArgs(java.util.Arrays.asList("-p", null))));
    check("neg-prof-trailing-po", refused(() -> ProfReportEmitter.parseRtsArgs(List.of("-po"))));
    check("neg-state-intact", RtsFlags.capabilities() == Runtime.getRuntime().availableProcessors() && !RtsFlags.compactGc());
    Code code = new Code() {
      public int run(int l, Fiber f) { return Abi.RETURN; }
      public Info info(int l) { return null; }
    };
    Thunk th = new Thunk(Info.thunk(code, 0, "w295:Thunk"));
    check("pos-thunk-fresh", !RtsErrorAndMonadOps.thunkIsEvaluated(th)
        && RtsErrorAndMonadOps.thunkFastPayload(th) == th);
    th.publish("v295");
    check("pos-thunk-evaluated", RtsErrorAndMonadOps.thunkIsEvaluated(th)
        && "v295".equals(RtsErrorAndMonadOps.thunkFastPayload(th)));
    check("neg-thunk-null", refused(() -> RtsErrorAndMonadOps.thunkFastPayload(null)));
    Fiber f = new Fiber(1_000_000L, 256, false);
    check("neg-profile-null-label", refused(() -> ProfileFrame.push(f, null)));
    check("pos-profile-push", ProfileFrame.push(f, "lbl") && ProfileFrame.frame().code.run(0, f) == Abi.RETURN);
    LinkerCondyBootstrap.resetForTest();
    LinkerCondyBootstrap.publish("w295v", "val");
    Object hit = null;
    try { hit = LinkerCondyBootstrap.bootstrap(null, "n", Object.class, "u", "m", "w295v"); }
    catch (Throwable ignored) { }
    check("pos-condy-hit", "val".equals(hit));
    check("neg-condy-null-name", refused(() -> LinkerCondyBootstrap.bootstrap(null, null, Object.class, "u", "m", "w295v")));
    check("neg-condy-empty-symbol", refused(() -> LinkerCondyBootstrap.publish("", "x")));
    boolean repOk = false;
    try { repOk = Linker.repCode("int") == Abi.REP_INT; } catch (Throwable ignored) { }
    check("pos-repcode", repOk);
    check("neg-repcode-null", refused(() -> Linker.repCode(null)));
    if (failures != 0) { System.out.println("w295-probe FAIL " + failures); System.exit(1); }
    System.out.println("w295-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W295Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W295RtsFlagsMonadLinkerTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "RtsFlags.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W295Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W295Probe.java"], classpath=[RTS], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS}")
  def test_positive(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("w295-probe PASS", p.stdout)
  def test_negative(self):
    p = self._probe()
    for leg in ("neg-n0", "neg-nx", "neg-kbare", "neg-size-suffix", "neg-cnan", "neg-po-dangling",
                "neg-prof-null-elem", "neg-prof-trailing-po", "neg-state-intact", "neg-thunk-null",
                "neg-profile-null-label", "neg-condy-null-name", "neg-condy-empty-symbol", "neg-repcode-null"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression_sources(self):
    flags = (SRC / "RtsFlags.java").read_text(encoding="utf-8")
    for sig in ("capabilities()", "stackSizeBytes()", "profiling()", "decodeSize"):
      self.assertIn(sig, flags)
    monad = (SRC / "RtsErrorAndMonadOps.java").read_text(encoding="utf-8")
    self.assertIn("isEvaluatedAcquire()", monad)
if __name__ == "__main__": unittest.main()
