# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w273-s3b topHandler01/exceptionsrun002 parity.
Root cause: Main's uncaught path mapped every USER payload to exit 1 +
"Uncaught exception", including ExitSuccess/ExitFailure(n) that native
GHC's real_handler exits silently with n (throwIO/exitWith probes: 7/0).
MallocOps recognised ExitCode only for C-callback upcalls, not main.
Fix: TopHandler.exitCode settles/unwraps SomeException and matches
ExitCode; Main.mapIoOutcome/classify exit silently with that code.
Regression: pre-fix TopHandler has no exitCode and Main has no branch.
Positive (+): ExitSuccess=0, ExitFailure(7)=7 bare and SomeException-
wrapped, through TopHandler.exitCode and Main.mapIoOutcome.
Negative (-): non-ExitCode Con and null payload stay exit 1 (null code).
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
public final class W273Probe {
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++;
  }
  private static Info info(String name) { return Info.constructor(name, 1, new byte[0]); }
  private static Con exitFailure(int n) {
    String nm = "ghc-internal:GHC.Internal.IO.Exception.ExitFailure";
    return new Con.R1(info(nm), new Con.W1(info("I#"), n));
  }
  private static Con exitSuccess() {
    return new Con.C0(info("ghc-internal:GHC.Internal.IO.Exception.ExitSuccess"));
  }
  private static int map(Object payload) {
    Main.IoOutcome o = new Main.IoOutcome();
    o.owned = true; o.saved = true; o.uncaught = true; o.payload = payload;
    o.state = FiberState.DONE; o.lastReturned = Abi.DONE;
    return Main.mapIoOutcome("prog.jar", null, o, false);
  }
  public static void main(String[] a) {
    check("pos-success-code", Integer.valueOf(0).equals(TopHandler.exitCode(exitSuccess())));
    check("pos-failure-code", Integer.valueOf(7).equals(TopHandler.exitCode(exitFailure(7))));
    Con some = new Con.R2(info("ghc-internal:GHC.Internal.Exception.Type.SomeException"), null, exitFailure(3));
    check("pos-somewrapped-code", Integer.valueOf(3).equals(TopHandler.exitCode(some)));
    check("pos-map-failure7", map(exitFailure(7)) == 7);
    check("pos-map-success0", map(exitSuccess()) == 0);
    check("pos-map-somewrapped3", map(some) == 3);
    Con other = new Con.C0(info("ghc-internal:GHC.Internal.Exception.ErrorCall"));
    check("neg-othercode-null", TopHandler.exitCode(other) == null);
    check("neg-nullcode-null", TopHandler.exitCode(null) == null);
    check("neg-map-other1", map(other) == Abi.EXIT_UNCAUGHT);
    check("neg-map-null1", map(null) == Abi.EXIT_UNCAUGHT);
    if (failures != 0) { System.out.println("w273-probe FAIL " + failures); System.exit(1); }
    System.out.println("w273-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W273Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W273TopHandlerExitTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "TopHandler.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W273Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W273Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive_exitcode_map(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("w273-probe PASS", p.stdout)
  def test_negative_non_exitcode_stays_1(self):
    p = self._probe()
    for leg in ("neg-othercode-null", "neg-nullcode-null", "neg-map-other1", "neg-map-null1"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression_tophandler_exitcode_leg(self):
    self.assertIn("exitCode", (RTS_SRC / "TopHandler.java").read_text(encoding="utf-8"))
    self.assertIn("TopHandler.exitCode", (RTS_SRC / "Main.java").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
