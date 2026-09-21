#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""IN-1 redo: clean discovers roots from gcroots/auto; never follows .cache symlinks."""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "cache_gcroots.py"
PY = os.environ.get("PYTHON", "python3")


def run_clean(repo: Path, auto: Path, *extra: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [PY, str(SCRIPT), "--root", str(repo), "--auto-dir", str(auto), "clean", *extra],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
    )


class CacheGcrootsCleanTests(unittest.TestCase):
    def test_makefile_no_longer_rms_cache(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("cache_gcroots.py", text)
        self.assertNotIn("\trm -rf .cache\n", text)

    def test_nested_auto_root_survives_clean(self) -> None:
        """IF-1: a root deeper than a direct child of .cache must be kept."""
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            auto = Path(td) / "auto"
            store = Path(td) / "store" / "hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh-pkg"
            repo.mkdir()
            auto.mkdir()
            store.mkdir(parents=True)
            cache = repo / ".cache"
            nested = cache / "forensics" / "rev" / "baseline"
            nested.mkdir(parents=True)
            link = nested / "baseline-hhhh"
            link.symlink_to(store)
            plain = cache / "scratch"
            plain.mkdir()
            (plain / "x").write_text("y", encoding="utf-8")
            # Authoritative auto root points at the nested link path (not the store).
            (auto / "root1").symlink_to(link.absolute())
            r = run_clean(repo, auto)
            self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
            self.assertTrue(link.is_symlink() or link.exists(), "nested root destroyed")
            self.assertFalse(plain.exists(), "disposable scratch survived")

    def test_symlinked_cache_removes_only_the_link(self) -> None:
        """IF-2: .cache -> elsewhere must not delete the target tree."""
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            real = Path(td) / "real-cache"
            auto = Path(td) / "auto"
            repo.mkdir()
            auto.mkdir()
            real.mkdir()
            precious = real / "keep-me"
            precious.write_text("data", encoding="utf-8")
            (repo / ".cache").symlink_to(real)
            r = run_clean(repo, auto)
            self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
            self.assertFalse((repo / ".cache").exists() or (repo / ".cache").is_symlink())
            self.assertTrue(precious.exists(), "followed symlink and deleted target")

    def test_unreadable_auto_entry_fails_closed(self) -> None:
        """IF-3: cannot classify → delete nothing, exit non-zero."""
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            auto = Path(td) / "auto"
            repo.mkdir()
            auto.mkdir()
            cache = repo / ".cache"
            cache.mkdir()
            victim = cache / "would-delete"
            victim.mkdir()
            bad = auto / "bad"
            bad.mkdir()  # not a symlink — readlink fails
            r = run_clean(repo, auto)
            self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertTrue(victim.exists(), "partial delete after enumeration failure")

    def test_missing_auto_dir_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            repo.mkdir()
            (repo / ".cache").mkdir()
            r = run_clean(repo, Path(td) / "missing-auto")
            self.assertNotEqual(r.returncode, 0)

    def test_idempotent_second_clean(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            auto = Path(td) / "auto"
            store = Path(td) / "store" / "iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii-pkg"
            repo.mkdir()
            auto.mkdir()
            store.mkdir(parents=True)
            cache = repo / ".cache"
            cache.mkdir()
            link = cache / "oracle"
            link.symlink_to(store)
            (auto / "r").symlink_to(link.absolute())
            r1 = run_clean(repo, auto)
            r2 = run_clean(repo, auto)
            self.assertEqual(r1.returncode, 0, r1.stderr + r1.stdout)
            self.assertEqual(r2.returncode, 0, r2.stderr + r2.stdout)
            self.assertTrue(link.is_symlink())

    def test_root_behind_escaping_symlinked_subdir_refuses(self) -> None:
        """I2-3: lexical under .cache but resolves outside → non-zero, nothing deleted."""
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            auto = Path(td) / "auto"
            outside = Path(td) / "outside"
            store = Path(td) / "store" / "jjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjj-pkg"
            repo.mkdir()
            auto.mkdir()
            outside.mkdir()
            store.mkdir(parents=True)
            cache = repo / ".cache"
            cache.mkdir()
            victim = cache / "scratch"
            victim.mkdir()
            (victim / "x").write_text("y", encoding="utf-8")
            sub = cache / "sub"
            sub.symlink_to(outside)
            oracle = outside / "oracle"
            oracle.symlink_to(store)
            # Auto root records the lexical path under .cache.
            (auto / "r").symlink_to((cache / "sub" / "oracle").absolute())
            r = run_clean(repo, auto)
            self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("REFUSE", r.stderr + r.stdout)
            self.assertTrue(victim.exists(), "partial delete after refusal")
            self.assertTrue(sub.is_symlink(), "symlink removed despite refusal")

    def test_root_behind_internal_symlinked_subdir_survives(self) -> None:
        """I2-3: symlink inside .cache that still points under .cache keeps the root."""
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            auto = Path(td) / "auto"
            store = Path(td) / "store" / "kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk-pkg"
            repo.mkdir()
            auto.mkdir()
            store.mkdir(parents=True)
            cache = repo / ".cache"
            other = cache / "other"
            other.mkdir(parents=True)
            oracle = other / "oracle"
            oracle.symlink_to(store)
            sub = cache / "sub"
            sub.symlink_to(other)
            plain = cache / "scratch"
            plain.mkdir()
            (plain / "x").write_text("y", encoding="utf-8")
            (auto / "r").symlink_to((cache / "sub" / "oracle").absolute())
            r = run_clean(repo, auto)
            self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
            self.assertTrue(sub.is_symlink(), "internal symlink subdir destroyed")
            self.assertTrue(oracle.is_symlink() or oracle.exists())
            self.assertFalse(plain.exists(), "disposable scratch survived")


if __name__ == "__main__":
    unittest.main()
