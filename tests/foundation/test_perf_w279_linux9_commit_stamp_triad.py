# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: linux9 receipts stamp commit; ghc prefers 9.14/shim.

Defect: ``run_linux9_stratified_perf.write_receipt`` never set the
top-level ``commit`` that ``ingest_linux9_stratified_perf`` requires
(INV-TEST-004 refuses missing/``unknown``), and ``--ghc`` defaulted
to ambient ``ghc`` (9.8.4 on linux9) instead of
``/build/linux9-shims/ghc`` / a GHC 9.14 binary.
"""
from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
import tempfile
import unittest
import unittest.mock
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))
import run_linux9_stratified_perf as runner  # noqa: E402

SHA = "a" * 64


def _fake_ghc(path: Path, version: str) -> Path:
    path.write_text(f'#!/bin/sh\necho "ghc {version}"\n', encoding="utf-8")
    path.chmod(0o755)
    return path


def _args(**kw) -> argparse.Namespace:
    base = dict(ghc="ghc", timeout=5, libdir=None, compiler_resolved=None,
                jar_compiler_resolved=None, harness_dir="benchmarks/harness",
                tiers="tier1", variants="stock", variant=None, seed=7,
                iterations=1, warmup=0, require_quiet_host=False,
                max_load_per_core=1.0, host="x86_64-linux-9",
                quiet_host={"quiet": True})
    base.update(kw)
    return argparse.Namespace(**base)


def _gap_cell() -> list[dict]:
    return [{"status": runner.cmb.STATUS_GAP, "canonical_source_sha256": SHA,
             "seeded_canary_passed": False, "benchmark": "fibx",
             "tier": "tier1", "variant": "stock", "note": "gap"}]


def _head() -> str:
    return subprocess.run(["git", "rev-parse", "HEAD"], cwd=ROOT,
                          capture_output=True, text=True,
                          check=True).stdout.strip()


class RegressionTests(unittest.TestCase):
    def test_receipt_always_stamps_git_head_commit(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w279-reg-") as tmp:
            out = Path(tmp) / "receipt.json"
            receipt = runner.write_receipt(_gap_cell(), _args(), out,
                                           runner.CANONICAL_PLATFORM)
            self.assertEqual(receipt["commit"], _head())
            on_disk = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(on_disk["commit"], _head())
            self.assertNotIn(receipt["commit"].lower(),
                             ("unknown", "unrecorded", ""))

    def test_ghc_parser_default_is_unresolved_not_ambient(self) -> None:
        args = runner.build_parser().parse_args([])
        self.assertIsNone(args.ghc)
        self.assertEqual(runner.discover_ghc("/explicit/ghc"), "/explicit/ghc")


class PositiveTests(unittest.TestCase):
    def test_shim_ghc_beats_old_ambient_on_path(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w279-pos-") as tmp:
            root = Path(tmp)
            old = _fake_ghc(root / "ghc", "9.8.4")
            shim = _fake_ghc(root / "shim-ghc", "9.14.1")
            with unittest.mock.patch.dict(os.environ, {"PATH": str(root)}):
                self.assertEqual(runner.discover_ghc(candidates=(shim,)),
                                 str(shim))
            self.assertTrue(old.is_file())

    def test_ghc_9_14_on_path_beats_older_ambient(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w279-pos14-") as tmp:
            root = Path(tmp)
            _fake_ghc(root / "ghc", "9.8.4")
            new = _fake_ghc(root / "ghc-9.14.1", "9.14.1")
            with unittest.mock.patch.dict(os.environ, {"PATH": str(root)}):
                self.assertEqual(runner.discover_ghc(candidates=()), str(new))

    def test_explicit_ghc_wins_and_ambient_9_14_kept(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w279-posx-") as tmp:
            root = Path(tmp)
            shim = _fake_ghc(root / "shim-ghc", "9.14.1")
            ambient = _fake_ghc(root / "ghc", "9.14.1")
            self.assertEqual(runner.discover_ghc("/explicit/ghc",
                                                 candidates=(shim,)),
                             "/explicit/ghc")
            with unittest.mock.patch.dict(os.environ, {"PATH": str(root)}):
                self.assertEqual(runner.discover_ghc(candidates=()),
                                 str(ambient))

    def test_git_head_commit_in_fresh_repo(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w279-posgit-") as tmp:
            repo = Path(tmp)
            for cmd in (["git", "init", "-q"], ["git", "config", "user.email", "t@t"],
                        ["git", "config", "user.name", "t"],
                        ["git", "config", "commit.gpgsign", "false"]):
                subprocess.run(cmd, cwd=repo, check=True, capture_output=True)
            (repo / "f.txt").write_text("x\n", encoding="utf-8")
            subprocess.run(["git", "add", "f.txt"], cwd=repo, check=True,
                           capture_output=True)
            subprocess.run(["git", "commit", "-qm", "init"], cwd=repo,
                           check=True, capture_output=True)
            head = subprocess.run(["git", "rev-parse", "HEAD"], cwd=repo,
                                  capture_output=True, text=True,
                                  check=True).stdout.strip()
            self.assertEqual(runner.git_head_commit(repo), head)


class NegativeTests(unittest.TestCase):
    def test_no_git_head_is_none_and_receipt_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w279-neg-") as tmp:
            root = Path(tmp)
            self.assertIsNone(runner.git_head_commit(root))
            out = root / "receipt.json"
            with self.assertRaises(ValueError):
                runner.write_receipt(_gap_cell(),
                                     _args(repo_root=root), out,
                                     runner.CANONICAL_PLATFORM)
            self.assertFalse(out.exists())

if __name__ == "__main__":
    unittest.main()
