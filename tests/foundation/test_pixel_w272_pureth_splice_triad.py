# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w272-s1b): bare top-level splice boundary.

Regression: ``T24081`` splices from ``Main.hs`` are bare column-zero
identifiers (``x``, ``y``, ``gen``) with no ``$(`` marker, and its
``TH.hs`` Q-bindings carry no splice either. The gate treated both
units as splice-free / quotation-data, so a ``runIO`` inside the
spliced Q-action was admitted while the identical ``$(do ...)``
shape (``ClosedFam1TH``) was refused. Fix: bare column-zero splice
lines count as executable splices (on the CPP-expanded masked gate
text), and siblings of a bare-splice top are scanned raw because
their Q-actions execute in the top unit. ``TH_overloaded_csp``
(runtime-only quotations, no splice) stays admitted.
"""
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402
PIN = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"
           "/testsuite/tests/th")
HARNESS = r'''
package ghcjvm.compiler.driver;
import ghcjvm.compiler.SourceDriver;
import java.nio.file.Files; import java.nio.file.Path;
import java.time.Duration; import java.util.List;
public final class W272Check {
  private W272Check() {}
  static void ok(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static SourceDriver.Request req(String top, Path dir) {
    return new SourceDriver.Request(top, dir.toAbsolutePath(),
        dir.resolve("out.jar").toAbsolutePath(), "-O1",
        Duration.ofSeconds(60), false, false, false, false, false, List.of());
  }
  static boolean refused(Path dir, String top) {
    var r = PureThPhaseHook.hooks().beforeFrontend(
        new DriverPhaseHooks.FrontendStageContext(req(top, dir)));
    return r.isPresent() && r.get().reason().contains("runIO");
  }
  public static void main(String[] a) throws Exception {
    Path tmp = Path.of(a[0]);
    String thBad = "module TH where\n"
        + "gen :: Q [Dec]\ngen = do { runIO (print 1); return [] }\n"
        + "badMacro = do { IMPURE (print 2); return [] }\n";
    String mainBare = "{-# LANGUAGE TemplateHaskell #-}\nimport TH\ngen\n";
    Path d1 = tmp.resolve("bad"); Files.createDirectories(d1);
    Files.writeString(d1.resolve("TH.hs"), thBad);
    Files.writeString(d1.resolve("Main.hs"), mainBare);
    ok(refused(d1, "Main.hs"), "regression: bare multimod splice runIO refused");
    String single = "module M where\n"
        + "#define IMPURE runIO\ngen :: Q [Dec]\n"
        + "gen = do { IMPURE (print 1); return [] }\ngen\n";
    var hit = PureThPhaseHook.evaluateSource("M", single);
    ok(hit.isPresent() && hit.get().reason().contains("runIO"),
        "regression: bare single-file macro-fed runIO refused: " + hit);
    String thGood = "module TH where\n"
        + "gen :: Q [Dec]\ngen = do { a <- lookupValueName \"a\"; pure [] }\n"
        + "x = [d| f = 1 |]\n";
    Path d2 = tmp.resolve("good"); Files.createDirectories(d2);
    Files.writeString(d2.resolve("TH.hs"), thGood);
    Files.writeString(d2.resolve("Main.hs"),
        "{-# LANGUAGE TemplateHaskell #-}\nimport TH\nx\ngen\nmain = return ()\n");
    ok(!refused(d2, "Main.hs"), "positive: pure bare multimod splice admits");
    String csp = "module C where\n"
        + "main = print $ runIdentity ((\\q -> [| q |]) ())\n"
        + "rt = runIO\n";
    ok(PureThPhaseHook.evaluateSource("C", csp).isEmpty(),
        "positive: runtime-only CSP-shaped unit admits");
    String closed = "module F where\n"
        + "$(do { d <- [d| type family Foo a where Foo Int = Int |]"
        + "; reportWarning (pprint d); return [] })\n";
    ok(PureThPhaseHook.evaluateSource("F", closed).isEmpty(),
        "positive: pure ClosedFam1TH-shaped splice admits");
    System.out.println("W272 OK");
  }
}
'''


class PureThBareSplice(unittest.TestCase):
    def test_java_legs(self):
        cp = [ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts",
              ROOT / ".build/jvm/validator"]
        if not all(p.is_dir() for p in cp):
            self.skipTest("compiler classes absent: run make compiler-build-fast")
        hook = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java"
        with tempfile.TemporaryDirectory(prefix="w272-") as td:
            src = Path(td) / "W272Check.java"
            src.write_text(HARNESS, encoding="utf-8")
            out = cached_javac([hook, src], classpath=cp)
            javac_home = Path(shutil.which("javac")).parent.parent
            run = subprocess.run(
                [str(javac_home / "bin/java"), "-cp",
                 ":".join([str(out), *[str(p) for p in cp]]),
                 "ghcjvm.compiler.driver.W272Check", td],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:] + run.stdout)
            self.assertIn("W272 OK", run.stdout)

    def test_pinned_t24081_admits(self):
        th = PIN / "should_compile/T24081/TH.hs"
        main = PIN / "should_compile/T24081/Main.hs"
        if not (th.is_file() and main.is_file()):
            self.skipTest("pinned GHC source unavailable")
        # The pinned unit is the multimod positive: exercised by the
        # Java legs above in minimized form; here pin its bare shape.
        self.assertIn("\ngen\n", main.read_text(encoding="utf-8"))
        self.assertIn("lookupValueName", th.read_text(encoding="utf-8"))


if __name__ == "__main__":
    unittest.main()
