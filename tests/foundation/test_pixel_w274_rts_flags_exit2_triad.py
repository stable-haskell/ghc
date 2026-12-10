# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w274-s3d RTS-flag exit-2 cluster
(T12870a/d/g, T14497-compact, T2047, rtsflags002).

Root cause: w273-s3c taught the unpackaged Main lane bracket parsing, but
the packaged JarMain lane passed raw argv (``+RTS ... -RTS`` tokens) to
ProgramArgv, applied baked -D launch properties AFTER GHCRTS (inverting
pinned baked<env<argv order, so T12870g printed baked 3 not env 7), and
RtsFlags refused ``-B`` (rtsflags002 ``-with-rtsopts="-B -B -B"``).
Fix: JarMain applies launch properties (baked), then GHCRTS, then
RtsFlags.parse(argv) and passes only program args; Main applies baked
properties before env too; -B acknowledges ringBell (pinned case 'B').
Regression: pre-fix JarMain has no RtsFlags.parse call, env-before-props
order, and no ringBell.
Positive (+): T12870a/d args, T12870g env-over-baked then argv-over-env,
T2047/T14497-compact -c, rtsflags002 repeated -B (argv, GHCRTS, property).
Negative (-): -Bfoo, -G0, bad ringBell/generations properties refuse
fail-closed with state unchanged.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.util.List;
public final class W274Probe {
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++;
  }
  private static boolean refused(Runnable r) {
    try { r.run(); return false; } catch (IllegalStateException e) { return true; }
  }
  private static void reset() {
    RtsFlags.resetForTest();
    System.clearProperty("ghcjvm.rts.generations");
    System.clearProperty("ghcjvm.rts.ringBell");
  }
  public static void main(String[] a) {
    reset();
    List<String> p = RtsFlags.parse(List.of("+RTS", "-G2", "-RTS", "arg1", "--RTS", "+RTS", "arg2"));
    check("pos-t12870ad", p.equals(List.of("arg1", "+RTS", "arg2")) && RtsFlags.generations() == 2);
    reset();
    System.setProperty("ghcjvm.rts.generations", "3");
    RtsFlags.applyLaunchProperties();
    RtsFlags.applyEnv("-G7");
    check("pos-t12870g-env-over-baked", RtsFlags.generations() == 7);
    RtsFlags.parse(List.of("+RTS", "-G5", "-RTS"));
    check("pos-argv-over-env", RtsFlags.generations() == 5);
    reset();
    check("pos-t2047-compact", RtsFlags.parse(List.of("+RTS", "-c", "-RTS")).isEmpty() && RtsFlags.compactGc());
    reset();
    check("pos-rtsflags002-B", RtsFlags.parse(List.of("+RTS", "-B", "-B", "-B", "-RTS")).isEmpty() && RtsFlags.ringBell());
    reset();
    RtsFlags.applyEnv("-B -B");
    check("pos-ghcrts-B", RtsFlags.ringBell());
    reset();
    System.setProperty("ghcjvm.rts.ringBell", "true");
    RtsFlags.applyLaunchProperties();
    check("pos-prop-ringbell", RtsFlags.ringBell());
    reset();
    check("neg-bfoo", refused(() -> RtsFlags.parse(List.of("+RTS", "-Bfoo", "-RTS"))));
    check("neg-g0", refused(() -> RtsFlags.parse(List.of("+RTS", "-G0", "-RTS"))));
    System.setProperty("ghcjvm.rts.ringBell", "maybe");
    check("neg-bad-ringbell-prop", refused(() -> RtsFlags.applyLaunchProperties()));
    System.clearProperty("ghcjvm.rts.ringBell");
    System.setProperty("ghcjvm.rts.generations", "0");
    check("neg-bad-gen-prop", refused(() -> RtsFlags.applyLaunchProperties()));
    check("neg-state-unchanged", RtsFlags.generations() == RtsFlags.DEFAULT_GENERATIONS && !RtsFlags.ringBell());
    if (failures != 0) { System.out.println("w274-probe FAIL " + failures); System.exit(1); }
    System.out.println("w274-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W274Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W274RtsFlagsExit2Triad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "RtsFlags.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W274Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W274Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive_rts_flags(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("w274-probe PASS", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe()
    for leg in ("neg-bfoo", "neg-g0", "neg-bad-ringbell-prop", "neg-bad-gen-prop", "neg-state-unchanged"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression_jarmain_bracket_parse_and_order(self):
    jar = (RTS_SRC / "JarMain.java").read_text(encoding="utf-8")
    self.assertIn("RtsFlags.parse(args)", jar)
    self.assertIn("progArgs.toArray(new String[0])", jar)
    self.assertLess(jar.index("RtsFlags.applyLaunchProperties()"), jar.index("RtsFlags.applyEnv()"))
    self.assertLess(jar.index("RtsFlags.applyEnv()"), jar.index("RtsFlags.parse(args)"))
    main = (RTS_SRC / "Main.java").read_text(encoding="utf-8")
    self.assertLess(main.index("RtsFlags.applyLaunchProperties()"), main.index("RtsFlags.applyEnv()"))
if __name__ == "__main__": unittest.main()
