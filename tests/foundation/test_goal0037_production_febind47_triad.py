# SPDX-License-Identifier: Apache-2.0
"""Retain dual-provider fingerprint checks across the unified GHC cutover.

A fixed bootstrap frontend used to leave duplicate-binder documents in a
cache keyed only by stage1. Exercise both historical provider identities,
then prove the new route accepts only the unified producer and recipe.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from unittest.mock import patch
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import build_testsuite_closure as btc  # noqa: E402
import closure_fixture72 as fx  # noqa: E402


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
    def setUp(self):
        oracle = tempfile.TemporaryDirectory()
        self.addCleanup(oracle.cleanup)
        self.lib = Path(oracle.name) / "lib"
        self.lib.mkdir()
        self.enterContext(patch.object(btc, "PINNED_GHC", self.lib.parent / "bin/ghc"))

    def _prebuilt_tree(self, build: Path, fe_bytes: str):
        fe = _w(build / "boot-archive/frontend/bin/ghc-jvm-frontend", fe_bytes)
        # Fake producer: answer the --numeric-version probe explicitly
        # (9.14 oracle profile) before the existing fail-closed body;
        # a valid prebuilt tree never reaches generation.
        exe = _w(build / "stage1-ghc",
                 "#!/bin/sh\n"
                 "if [ \"${1:-}\" = \"--numeric-version\" ]; then "
                 "printf '%s\\n' '9.14'; exit 0; fi\n"
                 "exit 1\n")
        exe.chmod(0o755)
        cdir = fx.write_closure_tree(build / "testsuite-closure",
                                      btc.CLOSURE_SPECS,
                                      btc.OOT_REQUIRED_CONTENT)
        fp = btc.unified_producer_fingerprint(exe)
        (cdir / btc.FRONTEND_STAMP_NAME).write_text(fp + "\n", encoding="utf-8")
        # ensure returns the resolved build dir; hand back the same
        # spelling so the returned-path comparison is symlink-stable.
        return fe, exe, cdir.resolve(), fp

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

    def test_negative_missing_producer_or_libdir(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td)
            fe, exe, cdir, _ = self._prebuilt_tree(build, "bootstrap")
            stamp = cdir / btc.FRONTEND_STAMP_NAME
            stamp.write_text(btc.frontend_fingerprint(fe, exe=exe) + "\n")
            with patch.object(btc, "PINNED_SOURCE", build / "missing"):
                with self.assertRaisesRegex(ValueError, "source tree"):
                    btc.ensure_testsuite_closure(build, "exe-ghc", exe)
            self.lib.rmdir()
            with self.assertRaisesRegex(ValueError, "libdir"):
                btc.ensure_testsuite_closure(build, "exe-ghc", exe)
            exe.unlink()
            with self.assertRaisesRegex(ValueError, "stage1"):
                btc.ensure_testsuite_closure(build, "exe-ghc", exe)
            with self.assertRaisesRegex(ValueError, "java-compiler.*retired"):
                btc.ensure_testsuite_closure(build / "empty", "java-compiler")
            self.assertFalse((build / "empty/testsuite-closure").exists())

    def test_regression_partial_generation_earns_no_stamp(self):
        with tempfile.TemporaryDirectory() as td:
            build = Path(td)
            exe = _w(build / "stage1-ghc",
                     "#!/bin/sh\n"
                     "if [ \"${1:-}\" = \"--numeric-version\" ]; then "
                     "printf '%s\\n' '9.14'; exit 0; fi\n"
                     "exit 0\n")
            exe.chmod(0o755)
            cdir = build / "testsuite-closure"
            stale = _w(cdir / "base-4.22.0.0_Data.List.jstg.json", "stale-duplicate-binders\n")
            specs = [spec for spec in btc.CLOSURE_SPECS if spec[0] == stale.name]
            self.assertEqual(len(specs), 1)
            with patch.object(btc, "CLOSURE_SPECS", specs), self.assertRaises(ValueError):
                btc.ensure_testsuite_closure(build, "exe-ghc", exe)
            self.assertFalse((cdir / btc.FRONTEND_STAMP_NAME).exists())
            self.assertEqual(stale.read_text(encoding="utf-8"), "stale-duplicate-binders\n")


if __name__ == "__main__":
    unittest.main()
