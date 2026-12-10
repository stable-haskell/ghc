# SPDX-License-Identifier: Apache-2.0
"""W275-s2a triad: closure TH staging, --verify-loader, typed-HOF guards.

Regression: Data.Fixed (a boot ref-doc) references
``GHC.Internal.TH.Syntax.$p1Quote``; scanning only extra closure docs
missed that transitive need, so closure-archive compiled past a missing
TH ref-doc. Positive: transitive + direct TH needs resolve from staged
docs; a LoaderCheck-verified jar passes. Negative: absent TH docs stay
warn-not-refuse remotely (207-doc fallback) but refuse when strict; a
non-jar / LoaderCheck-failing archive never verifies; a dict method Pap
carrying captured lanes ($fBinaryChar2$hofspec10 shape) misses guards.
"""
import shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts")); sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402
import build_testsuite_closure_jar as jar  # noqa: E402

HARNESS = r'''
import ghcjvm.rts.*;
import java.util.*;
public final class W275Check {
  static Info mk(String n) { return new Info(null, 0, Abi.FUNCTION, n, 1, 0, 0, 0, 0, new byte[0]); }
  static Info mkPap() { return new Info(null, 0, Abi.PAP, "pap", 0, 0, 0, 0, 0, new byte[0]); }
  static void ok(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) {
    Info meth = mk("Data.Binary.Class.$fBinaryChar2$hofspec10");
    Info comb = mk("comb"); Info papInfo = mkPap();
    Pap zero = Pap.of0(papInfo, meth, 1);
    Pap captured = Pap.ofW1R1(papInfo, meth, 65L, new Object(), new byte[]{5, 0}, 1);
    Con dict = Con.ofRef1(0, zero);
    List<Object> data = Arrays.asList(null, null, dict.info, meth);
    ok(CombinatorSpecializer.guardDict(data, dict, 0), "zero-capture method hits");
    Con dict2 = Con.ofRef1(0, captured);
    ok(!CombinatorSpecializer.guardDict(
        Arrays.asList(null, null, dict2.info, meth), dict2, 0),
        "captured-lane hofspec method must miss");
    Pap combPap = Pap.ofW1R1(papInfo, comb, 65L, dict, new byte[]{5, 0}, 1);
    List<Object> wide = Arrays.asList(null, dict.info, meth, comb);
    ok(CombinatorSpecializer.guardWidePap(wide, combPap, 1, 1, 0), "wide zero hits");
    Pap combPap2 = Pap.ofW1R1(papInfo, comb, 65L, dict2, new byte[]{5, 0}, 1);
    ok(!CombinatorSpecializer.guardWidePap(wide, combPap2, 1, 1, 0),
        "wide captured-lane method must miss");
    System.out.println("W275 OK");
  }
}
'''


class ClosureThTransitive(unittest.TestCase):
    def _tree(self, td, staged=True):
        boot, clos, arch = Path(td, "boot"), Path(td, "clos"), Path(td, "boot-archive/docs")
        for d in (boot, clos, arch): d.mkdir(parents=True)
        (boot / "Data.Fixed.jstg.json").write_text(
            '{"refs":["GHC.Internal.TH.Syntax.$p1Quote"]}', encoding="utf-8")
        (clos / "Data.Array.Byte.jstg.json").write_text(
            '{"refs":["Data.Fixed","GHC.Internal.TH.Lift"]}', encoding="utf-8")
        if staged:
            (arch / "GHC.Internal.TH.Syntax.jstg.json").write_text("{}", encoding="utf-8")
            (arch / "GHC.Internal.TH.Lift.jstg.json").write_text("{}", encoding="utf-8")
        return boot, clos, Path(td)

    def test_regression_transitive_th_need_via_boot_refdoc(self):
        with tempfile.TemporaryDirectory() as td:
            boot, clos, build = self._tree(td)
            found, missing = jar._th_ref_docs(
                [boot / "Data.Fixed.jstg.json"], list(clos.glob("*.jstg.json")), clos, build, None)
            self.assertEqual([p.name for p in found],
                             ["GHC.Internal.TH.Syntax.jstg.json",
                              "GHC.Internal.TH.Lift.jstg.json"])
            self.assertEqual(missing, [])

    def test_negative_absent_th_remote_fallback_and_strict(self):
        with tempfile.TemporaryDirectory() as td:
            boot, clos, build = self._tree(td, staged=False)
            found, missing = jar._th_ref_docs(
                [boot / "Data.Fixed.jstg.json"], list(clos.glob("*.jstg.json")), clos, build, None)
            self.assertIn("GHC.Internal.TH.Syntax", missing)
            self.assertFalse(jar.th_missing_refuses(missing, strict=False))
            self.assertTrue(jar.th_missing_refuses(missing, strict=True))

    def test_canary_and_verify_wiring_in_sources(self):
        closure = (ROOT / "scripts/build_testsuite_closure.py").read_text(encoding="utf-8")
        self.assertIn('("Data.Fixed.jstg.json", "$p1Quote")', closure)
        src = Path(jar.__file__).read_text(encoding="utf-8")
        self.assertIn("--verify-loader", src); self.assertIn("ghcjvm.compiler.LoaderCheck", src)


GOOD_CLASS = b"\xca\xfe\xba\xbe\x00\x00\x00\x41" + b"\x00" * 32
class VerifyLoader(unittest.TestCase):
    def test_positive_valid_library_jar(self):
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "closure-archive.jar"
            with zipfile.ZipFile(p, "w") as z:
                z.writestr("hs/u/A.class", GOOD_CLASS); z.writestr("hs/u/A.link.json", "{}")
            self.assertTrue(jar.verify_loader("java", ("c.jar", "r.jar"), p))
            argv = jar.loader_check_argv("java", ("c.jar", "r.jar"), p)
            self.assertIn("ghcjvm.compiler.LoaderCheck", argv); self.assertIn("--program", argv)
    def test_negative_nonjar_badclass_and_no_manifest(self):
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "closure-archive.jar"; p.write_text("not a jar", encoding="utf-8")
            self.assertFalse(jar.verify_loader("java", ("c.jar",), p))
            with zipfile.ZipFile(p, "w") as z:
                z.writestr("hs/u/A.class", b"x"); z.writestr("hs/u/A.link.json", "{}")
            self.assertFalse(jar.verify_loader("java", ("c.jar",), p))
            with zipfile.ZipFile(p, "w") as z: z.writestr("hs/u/A.class", GOOD_CLASS)
            self.assertFalse(jar.verify_loader("java", ("c.jar",), p))


class CombinatorGuardShape(unittest.TestCase):
    def test_java_guards_refuse_captured_lane_method_paps(self):
        rts = ROOT / ".build/jvm/rts"
        if not rts.is_dir() or not shutil.which("javac"):
            self.skipTest("rts classes/javac absent: run make rts-build-fast")
        with tempfile.TemporaryDirectory(prefix="w275-") as td:
            src = Path(td) / "W275Check.java"; src.write_text(HARNESS, encoding="utf-8")
            spec = ROOT / "jvm/rts/src/ghcjvm/rts/CombinatorSpecializer.java"
            if not spec.is_file():
                spec = ROOT / "jvm/compiler/src/ghcjvm/compiler/CombinatorSpecializer.java"
            out = cached_javac([spec, src], classpath=[rts])
            java = Path(shutil.which("javac")).parent / "java"
            run = subprocess.run([str(java), "-cp", f"{out}:{rts}", "W275Check"],
                                 capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:] + run.stdout)
            self.assertIn("W275 OK", run.stdout)


if __name__ == "__main__":
    unittest.main()
