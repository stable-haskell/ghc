# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 febind47 triad: exe-ghc stamp binds frontend+exe+recipe.

Regression: under ``exe-ghc`` the closure stamp hashed only the stage1
binary, although the documents are emitted by the bootstrap
``ghc-jvm-frontend``. A frontend fix (e.g. duplicate OsPath binders)
therefore never invalidated present-but-stale documents. Positive:
identical providers keep a valid prebuilt tree a no-op. Negative:
a missing required provider yields no fallback fingerprint, a rebuild
under ``exe-ghc`` without the bootstrap frontend fails closed, and a
partial generation never earns a stamp.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402


def _w(p: Path, s: str) -> Path:
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(s, encoding="utf-8")
    return p


class CombinedFingerprintTriad(unittest.TestCase):
    def test_regression_frontend_bump_invalidates_exe_stamp(self):
        with tempfile.TemporaryDirectory() as td:
            fe = _w(Path(td) / "ghc-jvm-frontend", "frontend-v1")
            exe = _w(Path(td) / "ghc", "stage1-v1")
            cdir = Path(td) / "testsuite-closure"
            cdir.mkdir()
            fp1 = btc.frontend_fingerprint(fe, exe=exe)
            self.assertIsNotNone(fp1)
            (cdir / btc.FRONTEND_STAMP_NAME).write_text(fp1 + "\n", encoding="utf-8")
            self.assertTrue(btc.frontend_stamp_matches(cdir, fp1))
            exe_only = btc.frontend_fingerprint(exe)
            fe.write_text("frontend-v2-dup-binder-fix", encoding="utf-8")
            # The old exe-only identity is unchanged by the frontend fix...
            self.assertEqual(exe_only, btc.frontend_fingerprint(exe))
            # ...but the combined stamp now refuses the stale tree.
            self.assertFalse(btc.frontend_stamp_matches(
                cdir, btc.frontend_fingerprint(fe, exe=exe)))

    def test_positive_stable_and_role_separated(self):
        with tempfile.TemporaryDirectory() as td:
            fe = _w(Path(td) / "ghc-jvm-frontend", "frontend-v1")
            exe = _w(Path(td) / "ghc", "stage1-v1")
            base = btc.frontend_fingerprint(fe, exe=exe)
            self.assertEqual(base, btc.frontend_fingerprint(fe, exe=exe))
            self.assertNotEqual(base, btc.frontend_fingerprint(fe))
            self.assertNotEqual(base, btc.frontend_fingerprint(exe))
            exe.write_text("stage1-v2", encoding="utf-8")
            self.assertNotEqual(base, btc.frontend_fingerprint(fe, exe=exe))
            exe.write_text("stage1-v1", encoding="utf-8")
            fe.write_text("stage1-v1", encoding="utf-8")
            exe.write_text("frontend-v1", encoding="utf-8")
            self.assertNotEqual(base, btc.frontend_fingerprint(fe, exe=exe))

    def test_negative_missing_provider_yields_no_fallback(self):
        with tempfile.TemporaryDirectory() as td:
            fe = _w(Path(td) / "ghc-jvm-frontend", "frontend-v1")
            exe = _w(Path(td) / "ghc", "stage1-v1")
            gone = Path(td) / "absent"
            self.assertIsNone(btc.frontend_fingerprint(gone, exe=exe))
            self.assertIsNone(btc.frontend_fingerprint(fe, exe=gone))
            self.assertIsNone(btc.frontend_fingerprint(gone, exe=gone))
            cdir = Path(td) / "testsuite-closure"
            cdir.mkdir()
            self.assertFalse(btc.frontend_stamp_matches(cdir, None))


class EnsureRouteTriad(unittest.TestCase):
    def _prebuilt_tree(self, build: Path, fe_bytes: str):
        fe = _w(build / "boot-archive/frontend/bin/ghc-jvm-frontend", fe_bytes)
        exe = _w(build / "stage1-ghc", "stage1-v1")
        cdir = build / "testsuite-closure"
        cdir.mkdir(parents=True, exist_ok=True)
        for out_name, _u, _s, _m in btc.CLOSURE_SPECS:
            _w(cdir / out_name, "prebuilt\n")
        for markers in btc.OOT_REQUIRED_CONTENT.values():
            for fname, needle in markers:
                with (cdir / fname).open("a", encoding="utf-8") as fh:
                    fh.write(needle + "\n")
        fp = btc.frontend_fingerprint(fe, exe=exe)
        (cdir / btc.FRONTEND_STAMP_NAME).write_text(fp + "\n", encoding="utf-8")
        return fe, exe, cdir, fp

    def test_positive_valid_prebuilt_exe_route_is_noop(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td)
            _fe, exe, cdir, fp = self._prebuilt_tree(build, "not-executable")
            out = btc.ensure_testsuite_closure(
                build=build, backend_driver="exe-ghc", exe_ghc=exe)
            self.assertEqual(out, cdir)
            self.assertEqual(
                (cdir / btc.FRONTEND_STAMP_NAME).read_text(
                    encoding="utf-8").strip(), fp)
            kept = next(s[0] for s in btc.CLOSURE_SPECS
                        if s[3] not in btc.DRIVER_VENDORED_CLOSURE_MODULES)
            self.assertTrue((cdir / kept).is_file())

    def test_negative_rebuild_without_frontend_fails_closed(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td)
            exe = _w(build / "stage1-ghc", "stage1-v1")
            with self.assertRaises(ValueError):
                btc.ensure_testsuite_closure(
                    build=build, backend_driver="exe-ghc", exe_ghc=exe)
            # Legacy java-compiler clean-checkout no-op is preserved.
            out = btc.ensure_testsuite_closure(
                build=build, backend_driver="java-compiler")
            self.assertEqual(out, build / "testsuite-closure")

    def test_regression_partial_generation_earns_no_stamp(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td)
            fe = build / "boot-archive/frontend/bin/ghc-jvm-frontend"
            _w(fe, "#!/bin/sh\nexit 0\n")
            fe.chmod(0o755)
            exe = _w(build / "stage1-ghc", "stage1-v1")
            cdir = build / "testsuite-closure"
            cdir.mkdir(parents=True, exist_ok=True)
            stale = cdir / "base-4.22.0.0_Data.List.jstg.json"
            stale.write_text("stale-duplicate-binders\n", encoding="utf-8")
            if btc.PINNED_SOURCE.is_dir():
                btc.ensure_testsuite_closure(
                    build=build, backend_driver="exe-ghc", exe_ghc=exe)
                self.assertFalse((cdir / btc.FRONTEND_STAMP_NAME).exists())
                self.assertEqual(stale.read_text(encoding="utf-8"),
                                 "stale-duplicate-binders\n")
            else:
                with self.assertRaises(ValueError):
                    btc.ensure_testsuite_closure(
                        build=build, backend_driver="exe-ghc", exe_ghc=exe)


if __name__ == "__main__":
    unittest.main()
