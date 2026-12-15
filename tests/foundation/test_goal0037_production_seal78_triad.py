#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 seal78 triad: producer stamp binds generated doc bytes.

Regression: a matching stamp bound only producer inputs, so a doc
whose body was emptied (header still valid) rode pure reuse forever.
Positive: bound reuse is a producer-free no-op; a mutated/deleted
doc is targeted-rebuilt, re-stamped and re-bound, then reused.
Negative: mutated doc under a refusing/no-emitting producer, a
partial retry, and manifest-less pure reuse all fail closed with
no stamp, no manifest and prior documents untouched.
"""
from __future__ import annotations
import hashlib, json, sys, tempfile, unittest
from unittest.mock import patch
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import build_testsuite_closure as btc  # noqa: E402
import closure_fixture72 as fx  # noqa: E402

def _w(p: Path, s: str) -> Path:
    p.parent.mkdir(parents=True, exist_ok=True); p.write_text(s, encoding="utf-8"); return p

def _manifest(cdir: Path) -> str:
    lines = []
    for name in sorted(btc.expected_unified_docs(set())):
        f = cdir / name
        if f.is_file():
            lines.append("%s  %s\n" % (hashlib.sha256(f.read_bytes()).hexdigest(), name))
    return "".join(lines)

class Seal78Triad(unittest.TestCase):
    def setUp(self):
        self._orig = btc.PINNED_GHC
        self.addCleanup(lambda: setattr(btc, "PINNED_GHC", self._orig))
    def _fake(self, build: Path) -> Path:
        body = "\n".join([
            "import sys,json,itertools", "from pathlib import Path",
            fx.NUMERIC_VERSION_GUARD,
            "a=sys.argv[1:];out=Path(a[a.index('--jstg-out')+1]);out.mkdir(parents=True,exist_ok=True)",
            "unit=a[a.index('-this-unit-id')+1] if '-this-unit-id' in a else 'test-unit'",
            "cp=Path(%r);cp.parent.mkdir(parents=True,exist_ok=True)" % str(build / "calls.txt"),
            "n=cp.read_text().strip() if cp.exists() else '';n=(int(n)+1) if n.isdigit() else 1;cp.write_text(str(n))",
            "mode=Path(%r).read_text().strip()" % str(build / "mode.txt"),
            "if mode=='noop':sys.exit(0)",
            fx.emit_code()])
        exe = _w(build / "ghc", "#!/usr/bin/env python3\n" + body + "\n"); exe.chmod(0o755); return exe
    def _plain(self):
        return next(s for s in btc.CLOSURE_SPECS
            if s[1] != "ghc-internal" and s[1] not in btc.OOT_TARBALLS
            and s[1] not in btc.IN_TREE_BATCH_UNITS
            and s[3] not in btc.DRIVER_VENDORED_CLOSURE_MODULES
            and (btc.PINNED_SOURCE / s[2] / (s[3].replace(".", "/") + ".hs")).is_file())
    def _bound(self, td: str):
        build = Path(td) / "build"; exe = self._fake(build)
        oracle = Path(td) / "oracle"; btc.PINNED_GHC = oracle / "bin" / "ghc"
        lib = oracle / "lib"; lib.mkdir(parents=True); _w(lib / "settings", "settings-v1\n")
        fp = btc.unified_producer_fingerprint(exe, lib); self.assertIsNotNone(fp)
        cdir = fx.write_closure_tree(build / "testsuite-closure",
            btc.CLOSURE_SPECS, btc.OOT_REQUIRED_CONTENT)
        (cdir / btc.FRONTEND_STAMP_NAME).write_text(fp + "\n", encoding="utf-8")
        (cdir / btc.FRONTEND_DOCUMENTS_NAME).write_text(_manifest(cdir), encoding="utf-8")
        _w(build / "mode.txt", "valid")
        return build, exe, fp, cdir.resolve(), self._plain()
    def _ensure(self, build, exe):
        return btc.ensure_testsuite_closure(build=build, backend_driver="exe-ghc", exe_ghc=exe)
    def _calls(self, build):
        p = build / "calls.txt"; return int(p.read_text()) if p.exists() else 0
    def _kept(self, cdir, spec):
        name = next(s[0] for s in btc.CLOSURE_SPECS
            if s[3] not in btc.DRIVER_VENDORED_CLOSURE_MODULES and s[0] != spec[0])
        return name, (cdir / name).read_text(encoding="utf-8")
    def _mutate(self, cdir, spec) -> str:
        doc = json.loads((cdir / spec[0]).read_text(encoding="utf-8"))
        doc["bindings"] = []; bad = json.dumps(doc) + "\n"; _w(cdir / spec[0], bad); return bad
    def test_positive_bound_reuse_never_invokes_producer(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, fp, cdir, _s = self._bound(td); _w(build / "mode.txt", "noop")
            man = (cdir / btc.FRONTEND_DOCUMENTS_NAME).read_bytes()
            self.assertEqual(self._ensure(build, exe), cdir); self.assertEqual(self._calls(build), 0)
            self.assertEqual((cdir / btc.FRONTEND_STAMP_NAME).read_text().strip(), fp)
            self.assertEqual((cdir / btc.FRONTEND_DOCUMENTS_NAME).read_bytes(), man)
    def test_regression_mutated_body_rebuilt_then_reused(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, fp, cdir, spec = self._bound(td); bad = self._mutate(cdir, spec)
            self.assertEqual(self._ensure(build, exe), cdir)  # mode=valid
            self.assertNotEqual((cdir / spec[0]).read_text(encoding="utf-8"), bad)
            self.assertGreaterEqual(self._calls(build), 1)
            self.assertEqual((cdir / btc.FRONTEND_STAMP_NAME).read_text().strip(), fp)
            self.assertTrue((cdir / btc.FRONTEND_DOCUMENTS_NAME).is_file())
            calls = self._calls(build); _w(build / "mode.txt", "noop")
            self.assertEqual(self._ensure(build, exe), cdir); self.assertEqual(self._calls(build), calls)
    def test_negative_mutated_body_noop_refuses_unstamped(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, _fp, cdir, spec = self._bound(td); bad = self._mutate(cdir, spec)
            kept, before = self._kept(cdir, spec); _w(build / "mode.txt", "noop")
            with self.assertRaisesRegex(ValueError, "incomplete unified generation"):
                self._ensure(build, exe)
            self.assertFalse((cdir / btc.FRONTEND_STAMP_NAME).exists())
            self.assertFalse((cdir / btc.FRONTEND_DOCUMENTS_NAME).exists())
            self.assertEqual((cdir / spec[0]).read_text(encoding="utf-8"), bad)
            self.assertEqual((cdir / kept).read_text(encoding="utf-8"), before)
    def test_negative_absent_manifest_pure_reuse_never_restamps(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, _fp, cdir, spec = self._bound(td)
            # Exercise the whole-rebuild path with one real non-batch
            # source. The refusal must not depend on unrelated hsc2hs
            # availability or on finding unrelated package tarballs.
            self.enterContext(patch.object(btc, "CLOSURE_SPECS", [spec]))
            self.enterContext(patch.object(btc, "OOT_REQUIRED_CONTENT", {}))
            before = (cdir / spec[0]).read_text(encoding="utf-8")
            (cdir / btc.FRONTEND_DOCUMENTS_NAME).unlink(); _w(build / "mode.txt", "noop")
            with self.assertRaisesRegex(ValueError, "incomplete unified generation"):
                self._ensure(build, exe)
            self.assertFalse((cdir / btc.FRONTEND_STAMP_NAME).exists())
            self.assertFalse((cdir / btc.FRONTEND_DOCUMENTS_NAME).exists())
            self.assertEqual((cdir / spec[0]).read_text(encoding="utf-8"), before)
    def test_partial_retry_targeted_rebuild_binds(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, fp, cdir, spec = self._bound(td)
            man = (cdir / btc.FRONTEND_DOCUMENTS_NAME).read_text(encoding="utf-8")
            kept, before = self._kept(cdir, spec); (cdir / spec[0]).unlink()
            _w(build / "mode.txt", "noop")
            with self.assertRaisesRegex(ValueError, "incomplete unified generation"):
                self._ensure(build, exe)
            self.assertFalse((cdir / btc.FRONTEND_STAMP_NAME).exists())
            self.assertFalse((cdir / btc.FRONTEND_DOCUMENTS_NAME).exists())
            self.assertEqual((cdir / kept).read_text(encoding="utf-8"), before)
            _w(cdir / btc.FRONTEND_STAMP_NAME, fp + "\n")
            _w(cdir / btc.FRONTEND_DOCUMENTS_NAME, man); _w(build / "mode.txt", "valid")
            self.assertEqual(self._ensure(build, exe), cdir)
            self.assertTrue((cdir / spec[0]).is_file())
            calls = self._calls(build); _w(build / "mode.txt", "noop")
            self.assertEqual(self._ensure(build, exe), cdir); self.assertEqual(self._calls(build), calls)

if __name__ == "__main__":
    unittest.main()
