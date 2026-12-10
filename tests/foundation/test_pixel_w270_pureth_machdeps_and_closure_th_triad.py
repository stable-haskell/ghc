# SPDX-License-Identifier: Apache-2.0
"""W270 triad: PureTH MachDeps.h resolution + closure ghc-internal TH ref-docs.

Regression: `#include "MachDeps.h"` (T10245, cgrun071..080, T12136,
cas_int) failed closed `[CatCppError] missing include` because the gate
searched only the includer dir + user `-I`, never GHC's RTS include dir.
Positive: MachDeps.h found via configured GHC include dir threads its
defines; split/joined `-I` and `-include` dirs resolve. Negative: unknown
missing headers still refuse; containers TH ref-docs absent -> named.
W271-s1a: remote 207-doc staging warns-and-proceeds in the closure-jar
builder by default (bootstrap likewise warn-not-fails), while
--require-th-support still refuses fail-closed.
"""
import sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts")); sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402
import build_testsuite_closure_jar as jar  # noqa: E402

HARNESS = r'''
package ghcjvm.compiler.driver;
import java.nio.file.Files; import java.nio.file.Path; import java.util.List;
public final class W270Check {
  private W270Check() {}
  static void ok(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) throws Exception {
    Path tmp = Path.of(a[0]); Path inc = tmp.resolve("rts-include"); Files.createDirectories(inc);
    Files.writeString(inc.resolve("MachDeps.h"), "#define WORD_SIZE_IN_BITS 64\n");
    System.setProperty("ghcjvm.ghc.include.dir", inc.toString());
    String src = "#include \"MachDeps.h\"\nmodule M where\nx = WORD_SIZE_IN_BITS\n";
    Path file = tmp.resolve("M.hs"); Files.writeString(file, src);
    var err = PureThPhaseHook.includeGraphError("M", file, src,
        new PureThPhaseHook.CppDefineEnv(), List.of());
    ok(err.isEmpty(), "MachDeps regression: " + err);
    var env = PureThPhaseHook.threadHeaderDefines(
        new PureThPhaseHook.CppDefineEnv(), tmp, src, List.of());
    ok("64".equals(env.objects.get("WORD_SIZE_IN_BITS")), "defines threaded");
    var dirs = PureThPhaseHook.includeDirsFromFlags(
        List.of("-I", "inc2", "-Iinc3", "-include", "inc4/pre.h"), tmp);
    ok(dirs.contains(tmp.resolve("inc2").normalize()), "split -I: " + dirs);
    ok(dirs.contains(tmp.resolve("inc3").normalize()), "joined -I: " + dirs);
    ok(dirs.contains(tmp.resolve("inc4").normalize()), "-include dir: " + dirs);
    String bad = "#include \"nope_w270.h\"\nmodule M where\nx = 1\n";
    var refusal = PureThPhaseHook.includeGraphError("M", file, bad,
        new PureThPhaseHook.CppDefineEnv(), List.of());
    ok(refusal.isPresent() && refusal.get().contains("nope_w270.h"), "negative: " + refusal);
    String sysSrc = "#include \"ghcautoconf.h\"\nmodule M where\nx = 1\n";
    ok(PureThPhaseHook.includeGraphError("M", file, sysSrc,
        new PureThPhaseHook.CppDefineEnv(), List.of()).isEmpty(), "system header deferred");
    System.out.println("W270 OK");
  }
}
'''


class PureThMachDeps(unittest.TestCase):
    def test_java_legs(self):
        cp = [ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"]
        if not all(p.is_dir() for p in cp):
            self.skipTest("compiler classes absent: run make compiler-build-fast")
        with tempfile.TemporaryDirectory(prefix="w270-") as td:
            src = Path(td) / "W270Check.java"; src.write_text(HARNESS, encoding="utf-8")
            hook = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java"
            out = cached_javac([hook, src], classpath=cp)
            import subprocess
            javac_home = Path(__import__("shutil").which("javac")).parent.parent
            run = subprocess.run([str(javac_home / "bin/java"), "-cp",
                                  ":".join([str(out), *[str(p) for p in cp]]),
                                  "ghcjvm.compiler.driver.W270Check", td],
                                 capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:] + run.stdout)
            self.assertIn("W270 OK", run.stdout)


class ClosureThRefDocs(unittest.TestCase):
    def _tree(self, td, staged=True):
        boot, clos, arch = Path(td, "boot"), Path(td, "clos"), Path(td, "boot-archive/docs")
        for d in (boot, clos, arch): d.mkdir(parents=True)
        (boot / "GHC.Internal.TH.Syntax.jstg.json").write_text("{}", encoding="utf-8")
        (clos / "containers-0.8_Data.IntSet.Internal.jstg.json").write_text(
            '{"refs":["GHC.Internal.TH.Syntax","GHC.Internal.TH.Lift"]}', encoding="utf-8")
        if staged:
            (arch / "GHC.Internal.TH.Lift.jstg.json").write_text("{}", encoding="utf-8")
        return boot, clos, Path(td)

    def test_positive_found_in_boot_and_archive(self):
        with tempfile.TemporaryDirectory() as td:
            boot, clos, build = self._tree(td)
            found, missing = jar._th_ref_docs([boot / "GHC.Internal.TH.Syntax.jstg.json"],
                                              list(clos.glob("*.jstg.json")), clos, build, None)
            self.assertEqual([p.name for p in found],
                             ["GHC.Internal.TH.Syntax.jstg.json", "GHC.Internal.TH.Lift.jstg.json"])
            self.assertEqual(missing, [])

    def test_negative_referenced_but_absent(self):
        with tempfile.TemporaryDirectory() as td:
            boot, clos, build = self._tree(td, staged=False)
            found, missing = jar._th_ref_docs([], list(clos.glob("*.jstg.json")), clos, build, None)
            self.assertEqual(missing, ["GHC.Internal.TH.Syntax", "GHC.Internal.TH.Lift"])
            self.assertEqual(found, [])

    def test_w271_remote_missing_th_warns_unless_strict(self):
        miss = ["GHC.Internal.TH.Syntax", "GHC.Internal.TH.Lift"]
        self.assertFalse(jar.th_missing_refuses(miss, strict=False))  # remote
        self.assertTrue(jar.th_missing_refuses(miss, strict=True))    # strict
        self.assertFalse(jar.th_missing_refuses([], strict=True))
        src = Path(jar.__file__).read_text(encoding="utf-8")
        self.assertIn("--require-th-support", src)
        self.assertIn("GHC_JVM_REQUIRE_TH_SUPPORT", src)
        boot = (ROOT / "scripts/pixel_remote_bootstrap.sh").read_text(encoding="utf-8")
        self.assertIn("stage_th_support\n", boot)
        self.assertIn("warn-and-proceed", boot)

    def test_regression_unreferenced_th_not_required(self):
        with tempfile.TemporaryDirectory() as td:
            boot, clos, build = self._tree(td, staged=False)
            (clos / "containers-0.8_Data.IntSet.Internal.jstg.json").write_text("{}", encoding="utf-8")
            found, missing = jar._th_ref_docs([], list(clos.glob("*.jstg.json")), clos, build, None)
            self.assertEqual((found, missing), ([], []))


if __name__ == "__main__":
    unittest.main()
