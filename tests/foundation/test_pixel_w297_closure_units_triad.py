# SPDX-License-Identifier: Apache-2.0
"""W297 triad: missing closure units join closure-archive (boot untouched).

Regression: darwin-5 pixel logs (job-1881..1883/1899) refused rc=3 for
want of ghc-heap ``GHC.Exts.Heap.*``, os-string ``System.OsString.*``,
transformers ``Control.Monad.Trans.*``, TH ``Syntax/Lift/Quote`` +
``Boot.TH.Ppr`` (``mkName*``), vendored ``System.Mem.perform*GC`` /
``Control.Monad.{unless,forever,replicateM_}`` (without compiler-library modules).
Positive: specs verbatim, batch/in-tree routing, vendored+TH jar
inclusion, real javac class verifies. Negative: duplicate specs,
non-universe TH stems, corrupt class bytes fail closed.
"""
import shutil, sys, tempfile, unittest, zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts")); sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402
import build_testsuite_closure as btc  # noqa: E402
import build_testsuite_closure_jar as jar  # noqa: E402

SPECS = {
    ("ghc-heap-9.14_GHC.Exts.Heap.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap"),
    ("ghc-heap-9.14_GHC.Exts.Stack.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Stack"),
    ("os-string-2.0.8_System.OsString.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString"),
    ("os-string-2.0.8_System.OsString.Posix.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Posix"),
    ("transformers-0.6.1.2_Control.Monad.Trans.State.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.State"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Except.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Except"),
    ("GHC.Internal.TH.Syntax.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.TH.Syntax"),
    ("GHC.Internal.TH.Quote.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.TH.Quote"),
    ("ghc-boot-th-9.14_GHC.Boot.TH.Ppr.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.Boot.TH.Ppr"),
    ("GHC.Internal.Control.Monad.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad"),
}


class W297Units(unittest.TestCase):
    def test_regression_specs_present_verbatim(self):
        for want in SPECS:
            self.assertIn(want, btc.CLOSURE_SPECS, f"missing spec {want[0]}")
        self.assertIn(("containers-0.8_Data.Map.Internal.jstg.json", "containers-0.8",
                       "libraries/containers", "Data.Map.Internal"), btc.CLOSURE_SPECS)
        self.assertIn(("GHC.Internal.System.Mem.jstg.json", "ghc-internal",
                       "libraries/ghc-internal/src", "GHC.Internal.System.Mem"), btc.CLOSURE_SPECS)
        self.assertEqual(btc.OOT_TARBALLS.get("os-string-2.0.8"), "os-string-2.0.8.tar.gz")
        self.assertIn("GHC.Internal.TH.Quote", jar.ALWAYS_TH_STEMS)
        self.assertIn("GHC.Boot.TH.Ppr", jar.W297_EMITTED_TH_STEMS)
        self.assertIn("GHC.Internal.TH.Syntax", jar.W297_EMITTED_TH_STEMS)

    def test_positive_routing_and_sources(self):
        self.assertTrue(btc._is_batch_unit("os-string-2.0.8"))
        self.assertTrue(btc._is_batch_unit("transformers-0.6.1.2"))
        self.assertTrue(btc._is_batch_unit("ghc-heap-9.14"))
        self.assertTrue(btc._is_batch_unit("ghc-boot-th-9.14"))
        self.assertEqual(btc.OOT_EXTRA_FLAGS.get("os-string-2.0.8"), ["-cpp"])
        self.assertEqual(btc.OOT_EXTRA_FLAGS.get("ghc-heap-9.14"), ["-cpp"])
        mods = {s[3] for s in btc.CLOSURE_SPECS}
        for m in ("Control.Monad.Trans.Writer", "Control.Monad.Trans.Cont",
                  "System.OsString.Internal.Types", "GHC.Exts.Heap.Closures",
                  "GHC.Internal.TH.Lift", "GHC.Internal.TH.Lib"):
            self.assertIn(m, mods)
        if btc.PINNED_SOURCE.is_dir():
            for f, _u, rel, m in SPECS:
                p = btc.PINNED_SOURCE / rel / (m.replace(".", "/") + ".hs")
                if f.startswith(("os-string", "transformers")):
                    continue  # tarball-backed, not in pinned tree
                self.assertTrue(p.is_file(), f"no source for {f}: {p}")

    def test_positive_vendored_docs_located_deterministically(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            for rel in jar.VENDORED_CLOSURE_DOC_RELS:
                p = root / rel; p.parent.mkdir(parents=True, exist_ok=True)
                p.write_text("{}", encoding="utf-8")
            got = jar.vendored_closure_docs(root)
            self.assertEqual([p.name for p in got],
                             sorted(p.name for p in got))
            self.assertEqual({p.name for p in got},
                             {Path(r).name for r in jar.VENDORED_CLOSURE_DOC_RELS})
            # Absent vendored tree (sparse checkout): empty, never raises.
            self.assertEqual(jar.vendored_closure_docs(root / "absent"), [])

    def test_negative_duplicates_and_universe(self):
        names = [s[0] for s in btc.CLOSURE_SPECS]
        self.assertEqual(len(names), len(set(names)))
        pairs = [(s[1], s[3]) for s in btc.CLOSURE_SPECS]
        self.assertEqual(len(pairs), len(set(pairs)))
        self.assertNotIn("GHC.Boot.TH.Bogus", jar.W297_EMITTED_TH_STEMS)
        self.assertNotIn("GHC.Parser.String", jar.W297_EMITTED_TH_STEMS)
        # Only the exact ten-module ghc-9.14 subset rides compiler/;
        # every other compiler-library module (needing build-generated
        # headers, job-1916 regression) stays unspec'd/deferred.
        self.assertEqual(
            {(u, rel, m) for _fn, u, rel, m in btc.CLOSURE_SPECS
             if u == "ghc-9.14" or rel == "compiler"},
            {("ghc-9.14", "compiler", m) for m in (
                "GHC.SysTools.Ar", "GHC.Data.FastMutInt",
                "GHC.Data.FastString", "GHC.Data.StringBuffer",
                "GHC.Utils.Misc", "GHC.Utils.Panic.Plain",
                "GHC.Utils.BufHandle", "GHC.Utils.Ppr",
                "GHC.Data.Strict", "GHC.Types.SrcLoc")})
        # ghc-boot-9.14 carries exactly the four baseline rows plus
        # the GHC.Version/PackageInfo_ghc_boot pair (full literal rows).
        self.assertEqual(
            {s for s in btc.CLOSURE_SPECS if s[1] == "ghc-boot-9.14"},
            {("ghc-boot-9.14_GHC.Utils.Encoding.jstg.json", "ghc-boot-9.14",
              "libraries/ghc-boot", "GHC.Utils.Encoding"),
             ("ghc-boot-9.14_GHC.Utils.Encoding.UTF8.jstg.json",
              "ghc-boot-9.14", "libraries/ghc-boot",
              "GHC.Utils.Encoding.UTF8"),
             ("ghc-boot-9.14_GHC.Serialized.jstg.json", "ghc-boot-9.14",
              "libraries/ghc-boot", "GHC.Serialized"),
             ("ghc-boot-9.14_GHC.Data.SizedSeq.jstg.json", "ghc-boot-9.14",
              "libraries/ghc-boot", "GHC.Data.SizedSeq"),
             ("ghc-boot-9.14_GHC.Version.jstg.json", "ghc-boot-9.14",
              "libraries/ghc-boot", "GHC.Version"),
             ("ghc-boot-9.14_PackageInfo_ghc_boot.jstg.json",
              "ghc-boot-9.14", "libraries/ghc-boot",
              "PackageInfo_ghc_boot")})
        # Boot isolation: no *new* spec may reuse a demo-bootlib doc name
        # (pre-existing rows overlap by design; ensure unlinks those).
        boot = Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/demo-bootlib/docs")
        if boot.is_dir():
            self.assertTrue({s[0] for s in SPECS}.isdisjoint(
                {p.name for p in boot.glob("*.jstg.json")}))


class RealClassBytes(unittest.TestCase):
    def test_positive_javac_verifies_negative_corrupt_fails(self):
        if not shutil.which("javac"):
            self.skipTest("javac absent")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "W297Check.java"
            src.write_text("public final class W297Check { public static int v() { return 42; } }\n",
                           encoding="utf-8")
            klass = Path(cached_javac([src])) / "W297Check.class"
            self.assertTrue(klass.is_file())
            good = Path(td) / "good.jar"
            with zipfile.ZipFile(good, "w") as z:
                z.writestr("W297Check.class", klass.read_bytes()); z.writestr("x.link.json", "{}")
            self.assertTrue(jar.verify_loader("java", (), good))
            bad = Path(td) / "bad.jar"
            with zipfile.ZipFile(bad, "w") as z:
                z.writestr("W297Check.class", b"\xca\xfe\xba\xbe"); z.writestr("x.link.json", "{}")
            self.assertFalse(jar.verify_loader("java", (), bad))


if __name__ == "__main__":
    unittest.main()
