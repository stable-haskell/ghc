# SPDX-License-Identifier: Apache-2.0
"""W289 triad: ghc-boot-th-9.14 + ghc-internal TH units as closure refs.

Regression: TH pixel tests (T20842, T20711, T23968, T24111,
TH_overloaded_csp, TH_viewPatPrint, TH_nameSpace, T10734) need both
``GHC.Boot.TH.*`` (ghc-boot-th-9.14) and ``GHC.Internal.TH.Syntax``/
``TH.Lift`` (ghc-internal) as closure ``--ref-doc``s. Before w289 the
stem universe held only inventory ghc-internal stems and locate knew
only bare names, so unit-prefixed ``ghc-boot-th-9.14_GHC.Boot.TH.
Syntax.jstg.json`` staged docs were never found. Positive: direct,
transitive (via a located TH doc), and boot-ref-doc TH needs resolve
in pinned order. Negative: absent TH docs are missing (warn remotely,
refuse strict), non-universe stems are never pulled, and a corrupt
class byte fails jar verification.
"""
import shutil, sys, tempfile, unittest, zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts")); sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402
import build_testsuite_closure_jar as jar  # noqa: E402

HARNESS = "public final class W289Check { public static int v() { return 42; } }\n"
STAGED = {
    "GHC.Internal.TH.Syntax.jstg.json": '{"refs":["GHC.Boot.TH.Syntax"]}',
    "GHC.Internal.TH.Lift.jstg.json": "{}",
    "ghc-boot-th-9.14_GHC.Boot.TH.Syntax.jstg.json": "{}",
    "ghc-boot-th-9.14_GHC.Boot.TH.Quote.jstg.json": '{"refs":["GHC.Boot.TH.Syntax"]}',
}


class ThUnits(unittest.TestCase):
    def _tree(self, td, staged=True):
        boot, clos, arch = Path(td, "boot"), Path(td, "clos"), Path(td, "boot-archive/docs")
        for d in (boot, clos, arch):
            d.mkdir(parents=True)
        (boot / "Data.Fixed.jstg.json").write_text(
            '{"refs":["GHC.Internal.TH.Syntax.$p1Quote"]}', encoding="utf-8")
        (clos / "Data.Array.Byte.jstg.json").write_text(
            '{"refs":["GHC.Internal.TH.Lift","GHC.Boot.TH.Quote",'
            '"GHC.Boot.TH.Syntax.$p1Quote","GHC.Boot.TH.Bogus"]}', encoding="utf-8")
        if staged:
            for name, body in STAGED.items():
                (arch / name).write_text(body, encoding="utf-8")
        return boot, clos, Path(td)

    def _refs(self, td, staged=True):
        boot, clos, build = self._tree(td, staged)
        return jar._th_ref_docs([boot / "Data.Fixed.jstg.json"],
                                list(clos.glob("*.jstg.json")), clos, build, None)

    def test_regression_unit_prefixed_boot_th_syntax_located(self):
        with tempfile.TemporaryDirectory() as td:
            found, missing = self._refs(td)
            names = [p.name for p in found]
            self.assertIn("ghc-boot-th-9.14_GHC.Boot.TH.Syntax.jstg.json", names)
            self.assertIn("ghc-boot-th-9.14_GHC.Boot.TH.Quote.jstg.json", names)
            self.assertIn("GHC.Internal.TH.Syntax.jstg.json", names)
            self.assertIn("GHC.Internal.TH.Lift.jstg.json", names)
            self.assertEqual(missing, [])

    def test_positive_transitive_and_pinned_universe(self):
        self.assertTrue(set(jar.BOOT_TH_STEMS) <= set(jar._th_stems()))
        self.assertTrue(set(jar.ALWAYS_TH_STEMS) <= set(jar._th_stems()))
        self.assertIn("GHC.Boot.TH.Syntax", jar.BOOT_TH_STEMS)
        self.assertTrue(set(jar.BOOT_TH_PEER_STEMS) <= set(jar._th_stems()))
        self.assertEqual(jar.th_doc_stem(
            "ghc-boot-th-9.14_GHC.Boot.TH.Syntax.jstg.json"), "GHC.Boot.TH.Syntax")
        self.assertEqual(jar.th_doc_stem("GHC.Internal.TH.Lift.jstg.json"),
                         "GHC.Internal.TH.Lift")
        with tempfile.TemporaryDirectory() as td:
            found, missing = self._refs(td)
            # Boot.TH.Syntax is also reachable transitively via the
            # located GHC.Internal.TH.Syntax doc; Bogus never pulled.
            self.assertNotIn("GHC.Boot.TH.Bogus", missing)
            self.assertFalse(any("Bogus" in p.name for p in found))
            self.assertEqual(missing, [])

    def test_negative_absent_th_warns_remote_refuses_strict(self):
        with tempfile.TemporaryDirectory() as td:
            found, missing = self._refs(td, staged=False)
            self.assertIn("GHC.Boot.TH.Syntax", missing)
            self.assertIn("GHC.Internal.TH.Lift", missing)
            self.assertFalse(jar.th_missing_refuses(missing, strict=False))
            self.assertTrue(jar.th_missing_refuses(missing, strict=True))
            self.assertEqual(found, [])


class RealClassBytes(unittest.TestCase):
    def test_positive_javac_class_verifies_negative_corrupt_fails(self):
        if not shutil.which("javac"):
            self.skipTest("javac absent")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "W289Check.java"; src.write_text(HARNESS, encoding="utf-8")
            out = cached_javac([src])
            klass = Path(out) / "W289Check.class"
            self.assertTrue(klass.is_file())
            data = klass.read_bytes()
            good = Path(td) / "good.jar"
            with zipfile.ZipFile(good, "w") as z:
                z.writestr("W289Check.class", data); z.writestr("x.link.json", "{}")
            self.assertTrue(jar.verify_loader("java", (), good))
            bad = Path(td) / "bad.jar"
            with zipfile.ZipFile(bad, "w") as z:
                z.writestr("W289Check.class", b"\xca\xfe\xba\xbe"); z.writestr("x.link.json", "{}")
            self.assertFalse(jar.verify_loader("java", (), bad))


if __name__ == "__main__":
    unittest.main()
