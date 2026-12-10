# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w273-s3c exit-2 cluster (T12870a/d/g,
T14497-compact, traceEvent).

Root cause: these tests pass run options to the program
(``+RTS -G2 -RTS arg1 --RTS +RTS arg2``, ``+RTS -c -RTS``,
``+RTS -ls -RTS``, ``GHCRTS=-G7``). Main.run rejected every trailing
token as usage (exit 2) and captured empty program argv; JarMain never
honoured -l/-c/-G or GHCRTS (initEventLogging had no production caller).
Fix: RtsFlags mirrors pinned RtsFlags.c brackets/order (baked, env,
argv), applies -G/-c/-l/-A, enables the TraceSink gate for -l<styles>;
Main parses trailing args into ProgramArgv, JarMain applies env then
-Dghcjvm.rts.* launch properties.
Regression: pre-fix Main has no RtsFlags.parse / progArgs capture.
Positive (+): T12870 argv filtering, -c ack, -ls gate, GHCRTS=-G7 then
argv override, implicit EOF bracket, launch properties.
Negative (-): -G0, -Gfoo, unknown and stray in-bracket tokens, bad -l
style all refuse fail-closed with generations unchanged.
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
public final class W273Probe {
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++;
  }
  private static boolean refused(Runnable r) {
    try { r.run(); return false; } catch (IllegalStateException e) { return true; }
  }
  private static void reset() { RtsFlags.resetForTest(); }
  public static void main(String[] a) {
    reset();
    List<String> p = RtsFlags.parse(List.of("+RTS", "-G2", "-RTS", "arg1", "--RTS", "+RTS", "arg2"));
    check("pos-t12870a-args", p.equals(List.of("arg1", "+RTS", "arg2")));
    check("pos-t12870a-gen2", RtsFlags.generations() == 2);
    reset();
    check("pos-compact-args", RtsFlags.parse(List.of("+RTS", "-c", "-RTS")).isEmpty());
    check("pos-compact-flag", RtsFlags.compactGc());
    reset();
    check("pos-trace-args", RtsFlags.parse(List.of("+RTS", "-ls", "-RTS")).isEmpty());
    check("pos-trace-gate", TraceSink.isEnabled() && "s".equals(RtsFlags.eventlogStyles()));
    reset();
    RtsFlags.applyEnv("-G7");
    check("pos-ghcrts-g7", RtsFlags.generations() == 7);
    RtsFlags.parse(List.of("+RTS", "-G3", "-RTS"));
    check("pos-argv-overrides-env", RtsFlags.generations() == 3);
    reset();
    check("pos-eof-bracket", RtsFlags.parse(List.of("+RTS", "-G5")).isEmpty() && RtsFlags.generations() == 5);
    check("pos-dashdash", RtsFlags.parse(List.of("--", "+RTS")).equals(List.of("--", "+RTS")));
    reset();
    System.setProperty("ghcjvm.rts.generations", "4");
    System.setProperty("ghcjvm.rts.eventlog", "true");
    System.setProperty("ghcjvm.rts.compactGc", "true");
    RtsFlags.applyLaunchProperties();
    check("pos-launch-props", RtsFlags.generations() == 4 && RtsFlags.compactGc() && TraceSink.isEnabled());
    System.clearProperty("ghcjvm.rts.generations");
    System.clearProperty("ghcjvm.rts.eventlog");
    System.clearProperty("ghcjvm.rts.compactGc");
    reset();
    check("neg-g0", refused(() -> RtsFlags.parse(List.of("+RTS", "-G0", "-RTS"))));
    check("neg-gfoo", refused(() -> RtsFlags.parse(List.of("+RTS", "-Gfoo", "-RTS"))));
    check("neg-unknown", refused(() -> RtsFlags.parse(List.of("+RTS", "-zzt", "-RTS"))));
    check("neg-stray", refused(() -> RtsFlags.parse(List.of("+RTS", "stray", "-RTS"))));
    check("neg-badlstyle", refused(() -> RtsFlags.parse(List.of("+RTS", "-l1", "-RTS"))));
    check("neg-gen-unchanged", RtsFlags.generations() == RtsFlags.DEFAULT_GENERATIONS);
    if (failures != 0) { System.out.println("w273-probe FAIL " + failures); System.exit(1); }
    System.out.println("w273-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W273Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W273CompactTraceExit2Triad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "RtsFlags.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W273Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W273Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive_rts_brackets(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("w273-probe PASS", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe()
    for leg in ("neg-g0", "neg-gfoo", "neg-unknown", "neg-stray", "neg-badlstyle", "neg-gen-unchanged"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression_main_trailing_args(self):
    main = (RTS_SRC / "Main.java").read_text(encoding="utf-8")
    self.assertIn("RtsFlags.parse", main)
    self.assertIn("ProgramArgv.capture(jar, progArgs)", main)
    self.assertIn("RtsFlags.applyLaunchProperties", (RTS_SRC / "JarMain.java").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
