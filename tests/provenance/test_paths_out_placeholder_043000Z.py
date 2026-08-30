#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""043000Z: Option A Paths_* $out placeholder — failing-first coverage."""
from __future__ import annotations

import importlib.util
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/paths_out_placeholder.py"


def _load():
    spec = importlib.util.spec_from_file_location("paths_out_placeholder", LIVE)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


class PathsOutPlaceholderTests(unittest.TestCase):
    def setUp(self) -> None:
        self.m = _load()

    def test_positive_rewrites_oracle_out_hash(self) -> None:
        text = (
            'bindir = "/nix/store/3h1j8bps6mh9gj1ba3ah2a5jpbim2g78-ghc-jvm-native-oracle-9.14'
            '/stage1/store/host/bin"\n'
        )
        new, n = self.m.placeholderize_paths_hs_text(text)
        self.assertEqual(n, 1)
        self.assertIn(self.m.PLACEHOLDER_STORE, new)
        self.assertNotIn("3h1j8bps6mh9gj1ba3ah2a5jpbim2g78", new)

    def test_positive_check_alternate_out_hash(self) -> None:
        text = (
            'libdir = "/nix/store/yw2v17c59hxrfkzi2gfl3yg1572j7l7d-ghc-jvm-native-oracle-9.14'
            '/stage1/store/host/lib"\n'
        )
        new, n = self.m.placeholderize_paths_hs_text(text)
        self.assertEqual(n, 1)
        self.assertEqual(
            new.count(self.m.PLACEHOLDER_STORE),
            1,
        )

    def test_negative_non_paths_module_untouched(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "Utils.hs"
            body = (
                'x = "/nix/store/3h1j8bps6mh9gj1ba3ah2a5jpbim2g78-ghc-jvm-native-oracle-9.14/x"\n'
            )
            p.write_text(body)
            r = self.m.rewrite_paths_hs_file(p)
            self.assertFalse(r["rewritten"])
            self.assertEqual(r["reason"], "not_paths_hs")
            self.assertEqual(p.read_text(), body)

    def test_negative_unrelated_store_path_untouched(self) -> None:
        text = 'p = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello-1.0/bin"\n'
        new, n = self.m.placeholderize_paths_hs_text(text)
        self.assertEqual(n, 0)
        self.assertEqual(new, text)

    def test_boundary_already_placeholder_is_noop_write(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "Paths_Cabal.hs"
            body = f'bindir = "{self.m.PLACEHOLDER_STORE}/stage1/store/host/bin"\n'
            p.write_text(body)
            r = self.m.rewrite_paths_hs_file(p)
            self.assertFalse(r["rewritten"])
            self.assertIn(r["reason"], ("no_oracle_store", "already_placeholder"))
            self.assertEqual(p.read_text(), body)

    def test_boundary_collect_only_paths_hs_argv(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            paths = Path(td) / "Paths_Cabal.hs"
            other = Path(td) / "Utils.hs"
            paths.write_text(
                'bindir = "/nix/store/3h1j8bps6mh9gj1ba3ah2a5jpbim2g78-ghc-jvm-native-oracle-9.14/b"\n'
            )
            other.write_text("module Utils where\n")
            argv = ["--make", "-O", str(paths), str(other)]
            found = self.m.collect_paths_hs_from_argv(argv, td)
            self.assertEqual(found, [str(paths.resolve())])
            results = self.m.apply_paths_out_placeholder(argv, td)
            self.assertEqual(len(results), 1)
            self.assertTrue(results[0]["rewritten"])
            self.assertIn(self.m.PLACEHOLDER_STORE, paths.read_text())
            self.assertEqual(other.read_text(), "module Utils where\n")

    def test_boundary_missing_file_skipped(self) -> None:
        argv = ["--make", "Paths_Missing.hs"]
        self.assertEqual(self.m.collect_paths_hs_from_argv(argv, "/tmp"), [])
        self.assertEqual(self.m.apply_paths_out_placeholder(argv, "/tmp"), [])

    def test_regression_053000Z_idir_discovers_paths_hs(self) -> None:
        """Cabal --make uses -i autogen; Paths_*.hs must be found there."""
        with tempfile.TemporaryDirectory() as td:
            autogen = Path(td) / "build" / "autogen"
            autogen.mkdir(parents=True)
            paths = autogen / "Paths_Cabal.hs"
            body = (
                'bindir = "/nix/store/njahz9aa7ab8vh3i7w5b4k2d18x6bs6w-'
                'ghc-jvm-native-oracle-9.14/stage1/store/host/bin"\n'
            )
            paths.write_text(body)
            argv = ["--make", f"-i{autogen}", "Distribution.Simple.Utils", "Paths_Cabal"]
            found = self.m.collect_paths_hs_from_argv(argv, td)
            self.assertEqual(found, [str(paths.resolve())])
            results = self.m.apply_paths_out_placeholder(argv, td)
            self.assertTrue(results[0]["rewritten"])
            self.assertIn(self.m.PLACEHOLDER_HASH, paths.read_text())
            self.assertNotIn("njahz9aa7ab8vh3i7w5b4k2d18x6bs6w", paths.read_text())

    def test_regression_053000Z_split_i_flag(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            autogen = Path(td) / "autogen"
            autogen.mkdir()
            paths = autogen / "Paths_Cabal_syntax.hs"
            paths.write_text(
                'x = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-'
                'ghc-jvm-native-oracle-9.14/y"\n'
            )
            argv = ["--make", "-i", str(autogen), "Paths_Cabal_syntax"]
            found = self.m.collect_paths_hs_from_argv(argv, td)
            self.assertEqual(found, [str(paths.resolve())])

    def test_negative_unrelated_module_not_collected_via_i(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            autogen = Path(td) / "autogen"
            autogen.mkdir()
            (autogen / "Utils.hs").write_text("module Utils where\n")
            argv = ["--make", f"-i{autogen}", "Utils"]
            self.assertEqual(self.m.collect_paths_hs_from_argv(argv, td), [])

    def test_regression_090000Z_alex_paths_not_rewritten(self) -> None:
        """Build-tool Paths must keep real $out; placeholder breaks alex datadir."""
        with tempfile.TemporaryDirectory() as td:
            autogen = Path(td) / "autogen"
            autogen.mkdir()
            alex = autogen / "Paths_alex.hs"
            body = (
                'datadir = "/nix/store/x9f9pxfdvqznb6kkgng2va1r33z7cfn3-'
                'ghc-jvm-native-oracle-9.14/stage1/store/build/lib/alex/share"\n'
            )
            alex.write_text(body)
            cabal = autogen / "Paths_Cabal.hs"
            cabal.write_text(
                'bindir = "/nix/store/x9f9pxfdvqznb6kkgng2va1r33z7cfn3-'
                'ghc-jvm-native-oracle-9.14/stage1/store/host/bin"\n'
            )
            argv = ["--make", f"-i{autogen}", "Paths_alex", "Paths_Cabal"]
            found = self.m.collect_paths_hs_from_argv(argv, td)
            self.assertEqual(found, [str(cabal.resolve())])
            results = self.m.apply_paths_out_placeholder(argv, td)
            self.assertTrue(results[0]["rewritten"])
            self.assertEqual(alex.read_text(), body)
            self.assertNotIn(self.m.PLACEHOLDER_HASH, alex.read_text())
            self.assertIn(self.m.PLACEHOLDER_HASH, cabal.read_text())
            r_alex = self.m.rewrite_paths_hs_file(alex)
            self.assertFalse(r_alex["rewritten"])
            self.assertEqual(r_alex["reason"], "not_placeholder_target")

    def test_regression_090000Z_happy_paths_not_rewritten(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "Paths_happy.hs"
            body = (
                'datadir = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-'
                'ghc-jvm-native-oracle-9.14/share"\n'
            )
            p.write_text(body)
            r = self.m.rewrite_paths_hs_file(p)
            self.assertFalse(r["rewritten"])
            self.assertEqual(r["reason"], "not_placeholder_target")
            self.assertEqual(p.read_text(), body)

    def test_regression_045000Z_rewrite_original_keeps_shadow_identity(self) -> None:
        """Pre-shadow rewrite: second stabilize sees identical bytes."""
        import shutil

        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            orig = root / "autogen" / "Paths_Cabal_syntax.hs"
            shadow = (
                root
                / ".p-det-optp-out-stable"
                / "autogen"
                / "Paths_Cabal_syntax.hs"
            )
            orig.parent.mkdir(parents=True)
            shadow.parent.mkdir(parents=True)
            body = (
                'bindir = "/nix/store/9cy8p1yhrwsm2mavffkxqln2fn7vxc36-'
                'ghc-jvm-native-oracle-9.14/stage1/store/host/bin"\n'
            )
            orig.write_text(body)
            # Correct order: placeholderize original, then copy to shadow.
            r = self.m.rewrite_paths_hs_file(orig)
            self.assertTrue(r["rewritten"])
            shutil.copy2(orig, shadow)
            self.assertEqual(orig.read_bytes(), shadow.read_bytes())
            # Second invocation: already placeholder; copy still identical.
            r2 = self.m.rewrite_paths_hs_file(orig)
            self.assertFalse(r2["rewritten"])
            self.assertEqual(orig.read_bytes(), shadow.read_bytes())
            self.assertIn(self.m.PLACEHOLDER_HASH, orig.read_text())

    def test_regression_045000Z_post_shadow_rewrite_breaks_identity(self) -> None:
        """Negative: mutating the shadow after copy diverges from original."""
        import shutil

        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            orig = root / "autogen" / "Paths_Cabal_syntax.hs"
            shadow = (
                root
                / ".p-det-optp-out-stable"
                / "autogen"
                / "Paths_Cabal_syntax.hs"
            )
            orig.parent.mkdir(parents=True)
            shadow.parent.mkdir(parents=True)
            body = (
                'bindir = "/nix/store/9cy8p1yhrwsm2mavffkxqln2fn7vxc36-'
                'ghc-jvm-native-oracle-9.14/stage1/store/host/bin"\n'
            )
            orig.write_text(body)
            shutil.copy2(orig, shadow)
            self.assertEqual(orig.read_bytes(), shadow.read_bytes())
            r = self.m.rewrite_paths_hs_file(shadow)
            self.assertTrue(r["rewritten"])
            self.assertNotEqual(orig.read_bytes(), shadow.read_bytes())
            self.assertIn("9cy8p1yhrwsm2mavffkxqln2fn7vxc36", orig.read_text())
            self.assertIn(self.m.PLACEHOLDER_HASH, shadow.read_text())

    def test_boundary_optp_call_site_applies_before_transform(self) -> None:
        """optp_out_stable must rewrite Paths before ghc_argv_after_transform."""
        optp = (ROOT / "nix/optp_out_stable.py").read_text(encoding="utf-8")
        apply_at = optp.find("apply_paths_out_placeholder(list(expanded_for_diag), cwd)")
        transform_at = optp.find("ghc_args, source_dirs, exec_cwd = ghc_argv_after_transform(")
        self.assertGreater(apply_at, 0)
        self.assertGreater(transform_at, 0)
        self.assertLess(apply_at, transform_at)
        self.assertNotIn(
            "apply_paths_out_placeholder(expand_response(ghc_args), run_cwd)",
            optp,
        )


if __name__ == "__main__":
    unittest.main()
