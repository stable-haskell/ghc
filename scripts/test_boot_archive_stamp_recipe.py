#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Recipe-drift freshness triad for boot_archive_stamp (INV-QUAL-007).

Regression: in a unified tree carrying the .1 boot recipe
(scripts/production_boot_docs.sh + scripts/production_boot_modules.txt)
and the testsuite-closure builder (scripts/build_testsuite_closure.py,
which produces the stamped .build/testsuite-closure cache), mutating
only a recipe file must change the unified source digest. Before the
fix the unified fingerprint ignored all three files, so a stale
boot-archive / closure stamp validated fresh against a drifted recipe.

Positive: sparse unified fixtures without the recipe files keep the
historical digest byte-for-byte; pure legacy trees are untouched even
when recipe files are present and drift; an unchanged unified tree
round-trips stamp -> check as fresh.

Negative: drift after stamping reports "stale" (never fresh); a recipe
path present but not a regular file fails closed; recipe files alone
(no unified .hs) still refuse a partial-toolchain stamp.
"""
from __future__ import annotations

import importlib.util
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

SCRIPT_DIR = Path(__file__).resolve().parent
_spec = importlib.util.spec_from_file_location(
    "boot_archive_stamp", SCRIPT_DIR / "boot_archive_stamp.py")
assert _spec is not None and _spec.loader is not None
stamp_mod = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(stamp_mod)

SRC = stamp_mod.SOURCE_SHA_KEY


def _write(root: Path, rel: str, data: bytes) -> Path:
    path = root / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data)
    return path


def _unified_tree(with_recipe: bool) -> tempfile.TemporaryDirectory:
    td = tempfile.TemporaryDirectory()
    root = Path(td.name)
    _write(root, "native-hs/mstg/Main.hs", b"module Main where\n")
    _write(root, "jvm/rts/src/R.java", b"class R {}\n")
    if with_recipe:
        _write(root, "scripts/production_boot_docs.sh", b"#!/bin/sh\n# recipe v1\n")
        _write(root, "scripts/production_boot_modules.txt", b"GHC.Internal.Base\n")
        _write(root, "scripts/build_testsuite_closure.py", b"# closure builder v1\n")
    return td


class RecipeDriftRegressionTest(unittest.TestCase):
    def test_modules_drift_changes_unified_source_digest(self) -> None:
        with _unified_tree(with_recipe=True) as td:
            root = Path(td)
            before = stamp_mod.compute_digests(root)[SRC]
            _write(root, "scripts/production_boot_modules.txt",
                   b"GHC.Internal.Base\nGHC.Internal.Arr\n")
            after = stamp_mod.compute_digests(root)[SRC]
            self.assertNotEqual(before, after)

    def test_docs_drift_changes_unified_source_digest(self) -> None:
        with _unified_tree(with_recipe=True) as td:
            root = Path(td)
            before = stamp_mod.compute_digests(root)[SRC]
            _write(root, "scripts/production_boot_docs.sh", b"#!/bin/sh\n# recipe v2\n")
            after = stamp_mod.compute_digests(root)[SRC]
            self.assertNotEqual(before, after)

    def test_closure_builder_drift_changes_unified_source_digest(self) -> None:
        # build_testsuite_closure.py produces the testsuite-closure cache
        # whose freshness stamp this same digest guards.
        with _unified_tree(with_recipe=True) as td:
            root = Path(td)
            before = stamp_mod.compute_digests(root)[SRC]
            _write(root, "scripts/build_testsuite_closure.py", b"# closure builder v2\n")
            after = stamp_mod.compute_digests(root)[SRC]
            self.assertNotEqual(before, after)


class RecipePositiveTest(unittest.TestCase):
    def test_sparse_unified_without_recipe_keeps_historical_digest(self) -> None:
        with _unified_tree(with_recipe=False) as td:
            root = Path(td)
            expected = stamp_mod.digest_entries([
                ("native-hs/mstg/Main.hs", b"module Main where\n"),
                ("jvm/rts/src/R.java", b"class R {}\n"),
                stamp_mod.UNIFIED_SENTINEL,
            ])
            self.assertEqual(stamp_mod.compute_digests(root)[SRC], expected)

    def test_legacy_tree_ignores_recipe_files(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            _write(root, "jvm/compiler/src/C.java", b"class C {}\n")
            _write(root, "jvm/rts/src/R.java", b"class R {}\n")
            _write(root, "scripts/production_boot_modules.txt", b"A\n")
            _write(root, "scripts/production_boot_docs.sh", b"v1\n")
            _write(root, "scripts/build_testsuite_closure.py", b"v1\n")
            before = stamp_mod.compute_digests(root)
            _write(root, "scripts/production_boot_modules.txt", b"B\n")
            _write(root, "scripts/production_boot_docs.sh", b"v2\n")
            _write(root, "scripts/build_testsuite_closure.py", b"v2\n")
            after = stamp_mod.compute_digests(root)
            self.assertEqual(before, after)
            expected = stamp_mod.digest_entries([
                ("jvm/compiler/src/C.java", b"class C {}\n"),
                ("jvm/rts/src/R.java", b"class R {}\n"),
            ])
            self.assertEqual(after[SRC], expected)

    def test_unchanged_unified_recipe_tree_stamps_fresh(self) -> None:
        with _unified_tree(with_recipe=True) as td:
            root = Path(td)
            evidence = _write(root, "producer-evidence.txt", b"producer=x\n")
            stamp_mod.stamp(evidence, root)
            result = stamp_mod.check(evidence, root)
            self.assertEqual(result["status"], stamp_mod.STATUS_FRESH)


class RecipeRefusalTest(unittest.TestCase):
    def test_recipe_drift_after_stamp_is_stale(self) -> None:
        with _unified_tree(with_recipe=True) as td:
            root = Path(td)
            evidence = _write(root, "producer-evidence.txt", b"producer=x\n")
            stamp_mod.stamp(evidence, root)
            _write(root, "scripts/production_boot_modules.txt", b"drifted\n")
            result = stamp_mod.check(evidence, root)
            self.assertEqual(result["status"], stamp_mod.STATUS_STALE)

    def test_recipe_path_present_but_not_a_file_fails_closed(self) -> None:
        with _unified_tree(with_recipe=False) as td:
            root = Path(td)
            (root / "scripts/production_boot_modules.txt").mkdir(parents=True)
            with self.assertRaises(stamp_mod.StampError):
                stamp_mod.compute_digests(root)

    def test_recipe_alone_does_not_form_a_toolchain(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            _write(root, "jvm/rts/src/R.java", b"class R {}\n")
            _write(root, "scripts/production_boot_modules.txt", b"A\n")
            with self.assertRaises(stamp_mod.StampError):
                stamp_mod.compute_digests(root)

    def test_bootstrap_epoch_covers_recipe_files(self) -> None:
        # Static parity: compute_boot_epoch must hash the same recipe
        # files (the bootstrap script cannot be sourced: it executes).
        text = (SCRIPT_DIR / "pixel_remote_bootstrap.sh").read_text(encoding="utf-8")
        start = text.index("compute_boot_epoch() {")
        end = text.index("\n}\n", start)
        body = text[start:end]
        for rel in ("scripts/production_boot_docs.sh",
                    "scripts/production_boot_modules.txt",
                    "scripts/build_testsuite_closure.py"):
            self.assertIn(rel, body)
        bash = subprocess.run(
            ["bash", "-n", str(SCRIPT_DIR / "pixel_remote_bootstrap.sh")],
            capture_output=True, text=True, timeout=30)
        self.assertEqual(bash.returncode, 0, bash.stderr)


if __name__ == "__main__":
    unittest.main(argv=[sys.argv[0], "-v"])
