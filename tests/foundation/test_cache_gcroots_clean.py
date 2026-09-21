#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""IN-1 redo: clean discovers roots from gcroots/auto; never follows .cache symlinks."""
from __future__ import annotations

import os
import subprocess
import sys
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
        phony = next(line for line in text.splitlines() if line.startswith(".PHONY:"))
        self.assertIn("protect-gcroots", phony.split())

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

    def test_nonsymlink_auto_entry_is_skipped_and_clean_continues(self) -> None:
        """I2-12 / I4-9: a stray non-symlink is skipped and clean continues.

        The expected outcome was inverted on purpose. Parent ``acebed8e``
        refuses the whole run (exit 2, victim left in place) because
        ``os.readlink`` on a regular file raises ``EINVAL``. This test
        expects exit 0, a skip warning, and the disposable directory
        deleted. That is the specified behaviour for a regular file that
        cannot name a path under ``.cache``, recorded so a green result is
        not read as the old fail-closed outcome.
        """
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            auto = Path(td) / "auto"
            repo.mkdir()
            auto.mkdir()
            cache = repo / ".cache"
            cache.mkdir()
            victim = cache / "would-delete"
            victim.mkdir()
            (auto / "stray").write_text("not a root\n", encoding="utf-8")
            r = run_clean(repo, auto)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("skipping non-symlink", r.stderr)
            self.assertFalse(victim.exists(), "clean did not proceed past the stray entry")

    def test_unreadable_auto_entry_fails_closed(self) -> None:
        """I4-4: an lstat error is a refusal, not a skip.

        Path.is_symlink() returns False when lstat raises, which used to
        classify an unreadable gcroots entry as disposable and continue.
        """
        sys.path.insert(0, str(ROOT / "scripts"))
        import cache_gcroots

        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            auto = Path(td) / "auto"
            repo.mkdir()
            auto.mkdir()
            cache = repo / ".cache"
            cache.mkdir()
            link = auto / "root"
            link.symlink_to(cache / "missing")
            real_lstat = os.lstat

            def boom(path, *args, **kwargs):
                if Path(path) == link:
                    raise OSError("denied")
                return real_lstat(path, *args, **kwargs)

            orig = cache_gcroots.os.lstat
            cache_gcroots.os.lstat = boom
            try:
                with self.assertRaises(SystemExit) as cm:
                    cache_gcroots.protected_targets(cache.resolve(), auto)
            finally:
                cache_gcroots.os.lstat = orig
            self.assertIn("REFUSE", str(cm.exception))
            self.assertIn("cannot stat", str(cm.exception))

    def test_vanished_auto_entry_is_skipped(self) -> None:
        """I5-2: FileNotFoundError between listing and lstat is not a refusal.

        Nix rotates gcroots/auto. An entry that is gone protects nothing.
        Refusing there bricks make clean. Every other OSError still refuses;
        that case is test_unreadable_auto_entry_fails_closed.
        """
        import io
        from contextlib import redirect_stderr

        sys.path.insert(0, str(ROOT / "scripts"))
        import cache_gcroots

        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            auto = Path(td) / "auto"
            repo.mkdir()
            auto.mkdir()
            cache = repo / ".cache"
            cache.mkdir()
            kept = cache / "kept"
            kept.mkdir()
            gone = auto / "gone"
            stay = auto / "stay"
            gone.symlink_to(kept)
            stay.symlink_to(kept)
            real_lstat = os.lstat

            def boom(path, *args, **kwargs):
                if Path(path) == gone:
                    raise FileNotFoundError(2, "No such file or directory", str(gone))
                return real_lstat(path, *args, **kwargs)

            orig = cache_gcroots.os.lstat
            cache_gcroots.os.lstat = boom
            buf = io.StringIO()
            try:
                with redirect_stderr(buf):
                    found = cache_gcroots.protected_targets(cache.resolve(), auto)
            finally:
                cache_gcroots.os.lstat = orig
            self.assertIn("vanished", buf.getvalue())
            self.assertTrue(
                any(p == kept.resolve() for p in found),
                f"scan did not continue to the remaining root: {found}",
            )

    def test_readlink_error_on_a_symlink_still_refuses(self) -> None:
        """IF-3 still holds for a symlink that cannot be read."""
        sys.path.insert(0, str(ROOT / "scripts"))
        import cache_gcroots

        with tempfile.TemporaryDirectory() as td:
            repo = Path(td) / "repo"
            auto = Path(td) / "auto"
            repo.mkdir()
            auto.mkdir()
            cache = repo / ".cache"
            cache.mkdir()
            link = auto / "root"
            link.symlink_to(cache / "missing")
            real_readlink = os.readlink

            def boom(path):
                if Path(path) == link:
                    raise OSError("denied")
                return real_readlink(path)

            orig = cache_gcroots.os.readlink
            cache_gcroots.os.readlink = boom
            try:
                with self.assertRaises(SystemExit) as cm:
                    cache_gcroots.protected_targets(cache.resolve(), auto)
            finally:
                cache_gcroots.os.readlink = orig
            self.assertIn("REFUSE", str(cm.exception))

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
