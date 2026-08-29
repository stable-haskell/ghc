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


if __name__ == "__main__":
    unittest.main()
