#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 complete70 triad: incomplete unified generation fails closed.

Regression: on the exe-ghc (unified) lane a skipped/refused/missing
document only withheld the stamp while ``ensure_testsuite_closure``
still returned success, and a stamp-write failure only printed.
Positive: ``expected_unified_docs`` names the exact files the unified
lane must produce; a complete rebuild emits, re-checks the recipe
fingerprint and stamps; a valid tree stays a no-op.
Negative: no-emit generation, settings drift during build and stamp
write failure raise ValueError with partial documents preserved and
no stamp left behind. The retired Java driver must refuse.
"""
from __future__ import annotations
import sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import build_testsuite_closure as btc  # noqa: E402
import closure_fixture72 as fx  # noqa: E402

def _w(p: Path, s: str) -> Path:
    p.parent.mkdir(parents=True, exist_ok=True); p.write_text(s, encoding="utf-8"); return p

class Complete70Triad(unittest.TestCase):
    def setUp(self):
        self._orig = btc.PINNED_GHC
        self.addCleanup(lambda: setattr(btc, "PINNED_GHC", self._orig))
    def _oracle(self, td: str) -> Path:
        oracle = Path(td) / "oracle"; btc.PINNED_GHC = oracle / "bin" / "ghc"
        return fx.make_oracle_lib(oracle / "lib")
    def _tree(self, build: Path, stamp: str | None) -> Path:
        cdir = fx.write_closure_tree(build / "testsuite-closure",
            btc.CLOSURE_SPECS, btc.OOT_REQUIRED_CONTENT)
        if stamp is not None:
            (cdir / btc.FRONTEND_STAMP_NAME).write_text(stamp + "\n", encoding="utf-8")
        return cdir.resolve()
    def _plain_spec(self):
        return next(s for s in btc.CLOSURE_SPECS
            if s[1] != "ghc-internal" and s[1] not in btc.OOT_TARBALLS
            and s[1] not in btc.IN_TREE_BATCH_UNITS
            and s[3] not in btc.DRIVER_VENDORED_CLOSURE_MODULES
            and (btc.PINNED_SOURCE / s[2] / (s[3].replace(".", "/") + ".hs")).is_file())
    def _fake_exe(self, build: Path, mode: str, settings: Path | None = None) -> Path:
        emit = fx.emit_code()
        if mode == "noop": body = "import sys\n" + fx.NUMERIC_VERSION_GUARD + "\nsys.exit(0)\n"
        elif mode == "mutate":
            body = ("import sys\n" + fx.NUMERIC_VERSION_GUARD + "\nfrom pathlib import Path\n"
                    f"Path({str(settings)!r}).write_text('settings-v2\\n')\n" + emit)
        else: body = "import sys\n" + emit
        exe = _w(build / "ghc", "#!/usr/bin/env python3\n" + body); exe.chmod(0o755); return exe
    def _setup_missing_plain(self, td: str, mode: str):
        build = Path(td) / "build"; lib = self._oracle(td)
        exe = self._fake_exe(build, mode, lib / "settings")
        fp = btc.unified_producer_fingerprint(exe, lib); self.assertIsNotNone(fp)
        cdir = self._tree(build, fp); spec = self._plain_spec()
        (cdir / spec[0]).unlink(); return build, exe, fp, cdir, spec
    def test_positive_expected_unified_docs_excludes_boot_and_vendored(self):
        boot = {"GHC.Internal.Types", "GHC.Internal.CString", "No.Such.Module"}
        vendored = {s[0] for s in btc.CLOSURE_SPECS
                    if s[3] in btc.DRIVER_VENDORED_CLOSURE_MODULES}
        boot_files = {s[0] for s in btc.CLOSURE_SPECS if s[3] in boot}
        self.assertTrue(vendored); self.assertTrue(boot_files)
        want = {s[0] for s in btc.CLOSURE_SPECS} - vendored - boot_files
        self.assertEqual(btc.expected_unified_docs(boot), want)
        self.assertEqual(btc.expected_unified_docs(set()),
                         {s[0] for s in btc.CLOSURE_SPECS} - vendored)
        self.assertEqual(boot, {"GHC.Internal.Types", "GHC.Internal.CString", "No.Such.Module"})
    def test_positive_fingerprint_binds_libdir_settings_contents(self):
        with tempfile.TemporaryDirectory() as td:
            lib = self._oracle(td); exe = _w(Path(td) / "ghc", "stage1-v1")
            fp = btc.unified_producer_fingerprint(exe, lib); self.assertIsNotNone(fp)
            self.assertEqual(fp, btc.unified_producer_fingerprint(exe, lib))
            (lib / "settings").write_text("settings-v2\n", encoding="utf-8")
            self.assertNotEqual(fp, btc.unified_producer_fingerprint(exe, lib))
            self.assertIsNone(btc.unified_producer_fingerprint(exe, Path(td) / "absent"))
    def test_regression_incomplete_generation_raises_removes_stamp_preserves_partial(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, _fp, cdir, spec = self._setup_missing_plain(td, "noop")
            kept = next(s[0] for s in btc.CLOSURE_SPECS
                        if s[3] not in btc.DRIVER_VENDORED_CLOSURE_MODULES and s[0] != spec[0])
            before = (cdir / kept).read_text(encoding="utf-8")
            with self.assertRaisesRegex(ValueError, "incomplete unified generation"):
                btc.ensure_testsuite_closure(build=build, backend_driver="exe-ghc", exe_ghc=exe)
            self.assertFalse((cdir / btc.FRONTEND_STAMP_NAME).exists())
            self.assertFalse((cdir / spec[0]).exists())
            self.assertEqual((cdir / kept).read_text(encoding="utf-8"), before)
    def test_positive_complete_rebuild_emits_and_stamps(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, fp, cdir, spec = self._setup_missing_plain(td, "emit")
            self.assertEqual(btc.ensure_testsuite_closure(
                build=build, backend_driver="exe-ghc", exe_ghc=exe), cdir)
            self.assertTrue((cdir / spec[0]).is_file())
            self.assertEqual((cdir / btc.FRONTEND_STAMP_NAME).read_text(
                encoding="utf-8").strip(), fp)
    def test_negative_recipe_fingerprint_mismatch_after_build(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, _fp, cdir, spec = self._setup_missing_plain(td, "mutate")
            with self.assertRaisesRegex(ValueError, "recipe fingerprint mismatch after build"):
                btc.ensure_testsuite_closure(build=build, backend_driver="exe-ghc", exe_ghc=exe)
            self.assertTrue((cdir / spec[0]).is_file())
            self.assertFalse((cdir / btc.FRONTEND_STAMP_NAME).exists())
    def test_negative_stamp_write_failure_fails_closed(self):
        if not btc.PINNED_SOURCE.is_dir(): self.skipTest("pinned GHC source tree absent")
        with tempfile.TemporaryDirectory() as td:
            build, exe, _fp, cdir, spec = self._setup_missing_plain(td, "emit")
            write = Path.write_text
            def fail_stamp(path, *args, **kwargs):
                if path.name == btc.FRONTEND_STAMP_NAME:
                    raise OSError("simulated stamp write failure")
                return write(path, *args, **kwargs)
            with mock.patch.object(Path, "write_text", fail_stamp):
                with self.assertRaisesRegex(ValueError, "stamp write failed"):
                    btc.ensure_testsuite_closure(
                        build=build, backend_driver="exe-ghc", exe_ghc=exe)
            self.assertTrue((cdir / spec[0]).is_file())
    def test_java_lane_refused_and_valid_unified_noop_preserved(self):
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "empty-java" / "testsuite-closure"
            with self.assertRaisesRegex(ValueError, "java-compiler.*retired"):
                btc.ensure_testsuite_closure(
                    build=out.parent, backend_driver="java-compiler")
            self.assertFalse(out.exists())
            self.assertFalse((out / btc.FRONTEND_STAMP_NAME).exists())
            build = Path(td) / "build"; lib = self._oracle(td)
            exe = fx.make_version_stub(build / "ghc")
            fp = btc.unified_producer_fingerprint(exe, lib)
            cdir = self._tree(build, fp)
            self.assertEqual(btc.ensure_testsuite_closure(
                build=build, backend_driver="exe-ghc", exe_ghc=exe), cdir)
            self.assertEqual((cdir / btc.FRONTEND_STAMP_NAME).read_text(
                encoding="utf-8").strip(), fp)

if __name__ == "__main__":
    unittest.main()
