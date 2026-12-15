# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 closure68 triad: exe:ghc is the unified document producer.
Regression: exe-ghc stamp bound the legacy bootstrap frontend (dual-
provider) and recipes invoked it. Positive: fresh unified stamp keeps a
valid tree a no-op; a missing plain doc rebuilds via
``exe:ghc --ghc-libdir <pinned> --jstg-out <stage>`` with no bootstrap
frontend present. Negative: old/missing stamps never accepted, missing
exe/libdir fails closed; legacy fingerprint retained and retired Java driver refused.
"""
from __future__ import annotations
import json, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import build_testsuite_closure as btc  # noqa: E402
import closure_fixture72 as fx  # noqa: E402

def _w(p: Path, s: str) -> Path:
    p.parent.mkdir(parents=True, exist_ok=True); p.write_text(s, encoding="utf-8"); return p

class Capture68Triad(unittest.TestCase):
    def setUp(self):
        self._orig = btc.PINNED_GHC
        self.addCleanup(lambda: setattr(btc, "PINNED_GHC", self._orig))
    def _oracle(self, td: str, with_lib: bool) -> Path:
        oracle = Path(td) / "oracle"; btc.PINNED_GHC = oracle / "bin" / "ghc"
        if with_lib: fx.make_oracle_lib(oracle / "lib")
        return oracle / "lib"
    def _tree(self, build: Path, stamp: str | None) -> Path:
        cdir = fx.write_closure_tree(build / "testsuite-closure",
            btc.CLOSURE_SPECS, btc.OOT_REQUIRED_CONTENT)
        if stamp is not None:
            (cdir / btc.FRONTEND_STAMP_NAME).write_text(stamp + "\n", encoding="utf-8")
        return cdir.resolve()
    def test_unified_fingerprint_is_fresh_and_binds_exe_and_libdir(self):
        with tempfile.TemporaryDirectory() as td:
            lib = self._oracle(td, True); lib2 = Path(td) / "lib2"; lib2.mkdir()
            fe = _w(Path(td) / "ghc-jvm-frontend", "frontend-v1"); exe = _w(Path(td) / "ghc", "stage1-v1")
            fp = btc.unified_producer_fingerprint(exe, lib); self.assertIsNotNone(fp)
            self.assertEqual(fp, btc.unified_producer_fingerprint(exe, lib))
            self.assertNotEqual(fp, btc.frontend_fingerprint(fe, exe=exe))
            self.assertNotEqual(fp, btc.frontend_fingerprint(fe))
            self.assertNotEqual(fp, btc.unified_producer_fingerprint(exe, lib2))
            cdir = Path(td) / "c"; cdir.mkdir()
            (cdir / btc.FRONTEND_STAMP_NAME).write_text(fp + "\n", encoding="utf-8")
            self.assertTrue(btc.frontend_stamp_matches(cdir, fp))
            self.assertFalse(btc.frontend_stamp_matches(cdir, btc.frontend_fingerprint(fe, exe=exe)))
            exe.write_text("stage1-v2", encoding="utf-8")
            self.assertNotEqual(fp, btc.unified_producer_fingerprint(exe, lib))
            gone = Path(td) / "absent"
            self.assertIsNone(btc.unified_producer_fingerprint(gone, lib))
            self.assertIsNone(btc.unified_producer_fingerprint(exe, gone))
            self.assertIsNone(btc.unified_producer_fingerprint(None, lib))
    def test_positive_valid_unified_tree_is_noop_without_bootstrap(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td) / "build"; lib = self._oracle(td, True)
            exe = fx.make_version_stub(build / "ghc")
            fp = btc.unified_producer_fingerprint(exe, lib); cdir = self._tree(build, fp)
            out = btc.ensure_testsuite_closure(build=build, backend_driver="exe-ghc", exe_ghc=exe)
            self.assertEqual(out, cdir)
            self.assertEqual((cdir / btc.FRONTEND_STAMP_NAME).read_text(encoding="utf-8").strip(), fp)
    def test_regression_old_dual_stamp_never_accepted(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td) / "build"; self._oracle(td, False)
            fe = _w(build / "boot-archive/frontend/bin/ghc-jvm-frontend", "v1"); exe = fx.make_version_stub(build / "ghc")
            old = btc.frontend_fingerprint(fe, exe=exe); cdir = self._tree(build, old)
            with self.assertRaisesRegex(ValueError, "unified document producer"):
                btc.ensure_testsuite_closure(build=build, backend_driver="exe-ghc", exe_ghc=exe)
            self.assertEqual((cdir / btc.FRONTEND_STAMP_NAME).read_text(encoding="utf-8").strip(), old)
    def test_negative_missing_stamp_libdir_exe_fail_closed_java_lane_refused(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td) / "build"; self._oracle(td, False); exe = fx.make_version_stub(build / "ghc")
            self._tree(build, None)
            with self.assertRaisesRegex(ValueError, "--ghc-libdir"):
                btc.ensure_testsuite_closure(build=build, backend_driver="exe-ghc", exe_ghc=exe)
            with self.assertRaises(ValueError):
                btc.ensure_testsuite_closure(build=build, backend_driver="exe-ghc", exe_ghc=Path(td) / "absent-ghc")
            with self.assertRaisesRegex(ValueError, "java-compiler.*retired"):
                btc.ensure_testsuite_closure(build=Path(td) / "empty", backend_driver="java-compiler")
            self.assertFalse((Path(td) / "empty" / "testsuite-closure").exists())
    def test_positive_rebuild_uses_exe_ghc_libdir_jstg_out(self):
        with tempfile.TemporaryDirectory() as td:
            if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
            build = Path(td) / "build"; lib = self._oracle(td, True); record = Path(td) / "argv.json"
            script = ("#!/usr/bin/env python3\nimport sys\n"
                + fx.NUMERIC_VERSION_GUARD + "\n"
                "import json\nfrom pathlib import Path\n"
                f"Path({str(record)!r}).write_text(json.dumps(sys.argv[1:]))\n"
                + fx.emit_code())
            exe = _w(build / "ghc", script); exe.chmod(0o755)
            spec = next(s for s in btc.CLOSURE_SPECS
                if s[1] != "ghc-internal" and s[1] not in btc.OOT_TARBALLS and s[1] not in btc.IN_TREE_BATCH_UNITS
                and s[3] not in btc.DRIVER_VENDORED_CLOSURE_MODULES
                and (btc.PINNED_SOURCE / s[2] / (s[3].replace(".", "/") + ".hs")).is_file())
            fp = btc.unified_producer_fingerprint(exe, lib); cdir = self._tree(build, fp)
            (cdir / spec[0]).unlink()
            btc.ensure_testsuite_closure(build=build, backend_driver="exe-ghc", exe_ghc=exe)
            self.assertTrue((cdir / spec[0]).is_file())
            argv = json.loads(record.read_text(encoding="utf-8"))
            self.assertEqual(argv[:2], ["--ghc-libdir", str(lib)]); self.assertEqual(argv[2], "--jstg-out")
            self.assertEqual((cdir / btc.FRONTEND_STAMP_NAME).read_text(encoding="utf-8").strip(), fp)

if __name__ == "__main__":
    unittest.main()
