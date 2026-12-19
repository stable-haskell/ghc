#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 fullstamp72 triad: unified docs stamp only when valid.

Regression: garbage emitted docs or wrong-header prebuilt docs under
a matching stamp stamped on presence; failed-batch leftovers were
claimed by a no-emit retry; exit-0-partial batches never retried.
Positive: valid emitted/prebuilt docs stamp; partial batch recovers.
Negative: invalid headers/refusal/no-emit retry raise, no stamp,
valid prior documents untouched; `check_closure_agrees` sees demo-bootlib.
"""
from __future__ import annotations
import json, os, sys, tempfile, unittest
from unittest.mock import patch
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402

def _w(p: Path, s: str) -> Path:
    p.parent.mkdir(parents=True, exist_ok=True); p.write_text(s, encoding="utf-8"); return p

def _doc(mod, unit, digest="abc", imports=None, bindings=None, version="2.3-draft"):
    return json.dumps({"version": version, "format": "jstg",
        "module": {"name": mod, "unit": unit}, "bindings": bindings or [],
        "interface": {"hash": digest, "imports": imports or []}}, separators=(",", ":"))

sys.path.insert(0, str(Path(__file__).resolve().parent))
import closure_fixture72 as fx  # noqa: E402

class Fullstamp72Triad(unittest.TestCase):
    def setUp(self):
        self._orig = btc.PINNED_GHC
        self.addCleanup(lambda: setattr(btc, "PINNED_GHC", self._orig))
    def _oracle(self, td: str) -> Path:
        oracle = Path(td) / "oracle"; btc.PINNED_GHC = oracle / "bin" / "ghc"
        lib = oracle / "lib"; lib.mkdir(parents=True); _w(lib / "settings", "settings-v1\n"); return lib
    def _tree(self, build: Path, stamp: str) -> Path:
        cdir = fx.write_closure_tree(build / "testsuite-closure",
            btc.CLOSURE_SPECS, btc.OOT_REQUIRED_CONTENT)
        (cdir / btc.FRONTEND_STAMP_NAME).write_text(stamp + "\n", encoding="utf-8"); return cdir.resolve()
    def _plain(self):
        return next(s for s in btc.CLOSURE_SPECS
            if s[1] != "ghc-internal" and s[1] not in btc.OOT_TARBALLS
            and s[1] not in btc.IN_TREE_BATCH_UNITS
            and s[3] not in btc.DRIVER_VENDORED_CLOSURE_MODULES
            and (btc.PINNED_SOURCE / s[2] / (s[3].replace(".", "/") + ".hs")).is_file())
    def _fake(self, build: Path, mode: str) -> Path:
        body = "\n".join([
            "import sys,json,itertools", "from pathlib import Path",
            fx.NUMERIC_VERSION_GUARD,
            "a=sys.argv[1:];out=Path(a[a.index('--jstg-out')+1]);out.mkdir(parents=True,exist_ok=True)",
            "unit=a[a.index('-this-unit-id')+1] if '-this-unit-id' in a else 'test-unit'",
            "cp=Path(%r);cp.parent.mkdir(parents=True,exist_ok=True)" % str(build / "calls.txt"),
            "n=cp.read_text().strip() if cp.exists() else '';n=(int(n)+1) if n.isdigit() else 1;cp.write_text(str(n))",
            "def modof(t): return '.'.join(reversed(list(itertools.takewhile(lambda x:x[:1].isupper(),list(reversed(t[:-3].split('/')))))))",
            "def emit(t,bad=False):",
            " m=modof(t);d={} if bad else {'version':'2.3-draft','format':'jstg','module':{'name':m,'unit':unit},'bindings':[],'interface':{'hash':'abc','imports':[]}}",
            " (out/(m+'.jstg.json')).write_text(json.dumps(d)+'\\n')",
            "tg=[t for t in a if t.endswith('.hs')]",
            "if %r=='noop':sys.exit(0)" % mode, "if %r=='refuse':sys.exit(3)" % mode,
            "if %r=='invalid':" % mode, " for t in tg: emit(t,True)", " sys.exit(0)",
            "if %r=='stalestage' and n==1:" % mode, " for t in tg: emit(t)", " sys.exit(3)",
            "if %r=='stalestage':sys.exit(0)" % mode,
            "if %r=='partialnoop':" % mode, " for t in (tg[:1] if n==1 else []): emit(t)", " sys.exit(0)",
            "if %r=='partialbatch':" % mode, " for t in (tg[:1] if n==1 else tg): emit(t)", " sys.exit(0)",
            "for t in tg: emit(t)"])
        exe = _w(build / "ghc", "#!/usr/bin/env python3\n" + body + "\n"); exe.chmod(0o755); return exe
    def _setup(self, td: str, mode: str):
        build = Path(td) / "build"; exe = self._fake(build, mode)
        fp = btc.unified_producer_fingerprint(exe, self._oracle(td)); self.assertIsNotNone(fp)
        cdir = self._tree(build, fp); spec = self._plain(); (cdir / spec[0]).unlink()
        return build, exe, fp, cdir, spec
    def _kept(self, cdir: Path, spec):
        name = next(s[0] for s in btc.CLOSURE_SPECS if s[3] not in btc.DRIVER_VENDORED_CLOSURE_MODULES and s[0] != spec[0])
        return name, (cdir / name).read_text(encoding="utf-8")
    def _ensure(self, build, exe): return btc.ensure_testsuite_closure(build=build, backend_driver="exe-ghc", exe_ghc=exe)
    def _stamp(self, cdir): return (cdir / btc.FRONTEND_STAMP_NAME).read_text(encoding="utf-8").strip()
    def test_regression_invalid_or_refused_emit_never_stamps(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        for mode in ("invalid", "refuse"):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory() as td:
                build, exe, _fp, cdir, spec = self._setup(td, mode)
                kept, before = self._kept(cdir, spec)
                with self.assertRaisesRegex(ValueError, "incomplete unified generation") as cm:
                    self._ensure(build, exe)
                if mode == "refuse": self.assertIn("skipped/refused/unemitted", str(cm.exception))
                self.assertFalse((cdir / btc.FRONTEND_STAMP_NAME).exists())
                self.assertFalse((cdir / spec[0]).exists())
                self.assertEqual((cdir / kept).read_text(encoding="utf-8"), before)
    def test_positive_valid_emitted_stamps(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, fp, cdir, spec = self._setup(td, "valid")
            self.assertEqual(self._ensure(build, exe), cdir)
            doc = json.loads((cdir / spec[0]).read_text(encoding="utf-8"))
            self.assertEqual(doc["module"]["name"], spec[3]); self.assertEqual(self._stamp(cdir), fp)
    def test_regression_stale_wrong_headers_refuse_untouched(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        muts = {"wrong-name": lambda d: d["module"].update(name="Wrong.Module"),
                "old": lambda d: d.update(version="2.0-draft"), "version": lambda d: d.update(version="9.9-draft"),
                "unit": lambda d: d["module"].update(unit=""),
                "bindings": lambda d: d.update(bindings={}), "hash": lambda d: d["interface"].update(hash="")}
        for label, mut in muts.items():
            with self.subTest(label=label), tempfile.TemporaryDirectory() as td:
                build, exe, _fp, cdir, spec = self._setup(td, "noop")
                doc = json.loads(_doc(spec[3], spec[1])); mut(doc); bad = json.dumps(doc) + "\n"
                _w(cdir / spec[0], bad); kept, before = self._kept(cdir, spec)
                with self.assertRaisesRegex(ValueError, "incomplete unified generation"):
                    self._ensure(build, exe)
                self.assertFalse((cdir / btc.FRONTEND_STAMP_NAME).exists())
                self.assertEqual((cdir / spec[0]).read_text(encoding="utf-8"), bad)
                self.assertEqual((cdir / kept).read_text(encoding="utf-8"), before)
    def test_positive_stale_wrong_name_rebuilt_and_stamped(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, fp, cdir, spec = self._setup(td, "valid")
            _w(cdir / spec[0], _doc("Wrong.Module", spec[1]) + "\n")
            self.assertEqual(self._ensure(build, exe), cdir)
            doc = json.loads((cdir / spec[0]).read_text(encoding="utf-8"))
            self.assertEqual(doc["module"]["name"], spec[3]); self.assertEqual(self._stamp(cdir), fp)
    def test_batch_partial_retry_and_stale_stage(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        for mode, ok in (("stalestage", False), ("partialnoop", False), ("partialbatch", True)):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory() as td:
                build = Path(td) / "build"; exe = self._fake(build, mode)
                # Stamp the same generated input that the batch retry uses.
                lib = self._oracle(td)
                _w(btc._ghc_boot_generated_build_dir()
                   / "PackageInfo_ghc_boot.hs",
                   "module PackageInfo_ghc_boot where\n"
                   "import Data.Version (Version (..))\nimport Prelude\n"
                   "version :: Version\nversion = Version [9,14] []\n")
                fp = btc.unified_producer_fingerprint(exe, lib); self.assertIsNotNone(fp)
                cdir = self._tree(build, fp)
                boot_specs = [s for s in btc.CLOSURE_SPECS
                              if s[1] == "ghc-boot-9.14"]
                self.assertEqual({s[3] for s in boot_specs},
                    {"GHC.Utils.Encoding", "GHC.Utils.Encoding.UTF8",
                     "GHC.Serialized", "GHC.Data.SizedSeq",
                     "GHC.Version", "PackageInfo_ghc_boot"})
                specs = [s for s in boot_specs
                         if (btc.PINNED_SOURCE / s[2] / (s[3].replace(".", "/") + ".hs")).is_file()]
                self.assertEqual({s[3] for s in specs},
                    {"GHC.Utils.Encoding", "GHC.Utils.Encoding.UTF8",
                     "GHC.Serialized", "GHC.Data.SizedSeq", "GHC.Version"})
                (cdir / specs[0][0]).unlink(); before = (cdir / specs[1][0]).read_text(encoding="utf-8")
                if ok:
                    self.assertEqual(self._ensure(build, exe), cdir); self.assertEqual(self._stamp(cdir), fp)
                else:
                    with self.assertRaisesRegex(ValueError, "incomplete unified generation"):
                        self._ensure(build, exe)
                    self.assertEqual((cdir / specs[0][0]).exists(), mode == "partialnoop")
                    self.assertEqual((cdir / specs[1][0]).read_text(encoding="utf-8"), before)
                self.assertEqual((cdir / btc.FRONTEND_STAMP_NAME).exists(), ok)

    @patch.dict(os.environ, GHC_JVM_BOOT_DOCS_DIR="")
    def test_check_closure_agrees_uses_demo_bootlib(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td) / "build"
            _w(build / "demo-bootlib" / "docs" / "M.jstg.json", _doc("M", "U", "hash1") + "\n")
            for digest, want_bad in (("hash2", True), ("hash1", False)):
                _w(build / "testsuite-closure" / "C.jstg.json",
                   _doc("C", "U", "hc", imports=[{"module": "M", "hash": digest}]) + "\n")
                got = btc.check_closure_agrees(build); self.assertEqual(bool(got), want_bad, got)
                if want_bad: self.assertIn("C", got[0]); self.assertIn("M", got[0])

    def test_check_closure_agrees_uses_only_explicit_docs(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td) / "build"
            docs = Path(td) / "installed-docs"
            _w(build / "demo-bootlib" / "docs" / "M.jstg.json", _doc("M", "U", "demo"))
            _w(build / "testsuite-closure" / "C.jstg.json",
               _doc("C", "U", "hc", imports=[{"module": "M", "hash": "installed"}]))
            with patch.dict(os.environ, GHC_JVM_BOOT_DOCS_DIR=str(docs)):
                docs.mkdir()
                self.assertIn("holds no *.jstg.json", " ".join(btc.check_closure_agrees(build)))
                _w(docs / "M.jstg.json", _doc("M", "U", "installed"))
                self.assertEqual(btc.check_closure_agrees(build), [])
                _w(docs / "M.jstg.json", _doc("M", "U", "stale"))
                mismatches = btc.check_closure_agrees(build)
                self.assertEqual(len(mismatches), 1)
                self.assertIn("C", mismatches[0])
                self.assertIn("M", mismatches[0])


if __name__ == "__main__":
    unittest.main()
