#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Unit tests for ADR 0014 review clocks in scripts/review_status.py."""
from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "review_status.py"


def _load_review_status():
    spec = importlib.util.spec_from_file_location("review_status_under_test", SCRIPT)
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class ReviewStatusClockTests(unittest.TestCase):
    def test_script_names_adr_0014_thresholds(self) -> None:
        text = SCRIPT.read_text(encoding="utf-8")
        self.assertIn("TREE_STOP = 200", text)
        self.assertIn("MODULE_STOP = 50", text)
        self.assertIn("module clock baseline: {last_tag}", text)
        self.assertIn("review-stop-waiver.json", text)
        # Old tree-wide-50 stop must not remain as the sole gate.
        self.assertNotIn("if n >= 50:", text)

    def test_waiver_file_records_expiry_at_review_2403(self) -> None:
        # Batch-5b SDRA-1: the verdict orders "no new ADR event" for the
        # mechanical F3 re-point, so an ACTIVE waiver scoped to that trigger
        # replaces the expired 0016 one (expires at the next review-* tag).
        path = ROOT / "state" / "review-stop-waiver.json"
        self.assertTrue(path.is_file())
        data = json.loads(path.read_text(encoding="utf-8"))
        self.assertTrue(data["active"])
        self.assertIsNone(data["expired_by"])
        self.assertEqual(data["since_review_tag"], "review-2403")
        self.assertEqual(data["decision_ref"], "jvm-ghc-gates/coord/verdicts/SHOW-A1-SDR-EXPORT-A-1de895b5.md")
        self.assertEqual(len(data["waives"]), 1)

    def test_live_review_status_exits_zero_after_review_tag(self) -> None:
        """After review-2403 the numeric clocks are inside the new interval.

        Batch-5b SDRA-1 trips the accepted-ADR event trigger; the verdict
        orders no new ADR event, so the SDRA-1 waiver is ACTIVE (soft) here.
        """
        proc = subprocess.run(
            [sys.executable, str(SCRIPT)],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        self.assertIn("last review tag: review-2403", proc.stdout)
        self.assertIn("module clock baseline: review-2403", proc.stdout)
        self.assertIn("review-stop waiver ACTIVE", proc.stdout)
        self.assertIn("SHOW-A1-SDR-EXPORT-A-1de895b5.md", proc.stdout)
        self.assertNotIn("stop feature work", proc.stderr)
        self.assertNotIn("REVIEW REQUIRED", proc.stderr)

    def test_waiver_expires_when_review_tag_moves(self) -> None:
        rs = _load_review_status()
        fake = {
            "active": True,
            "since_review_tag": "review-1421",
            "decision_ref": "test",
        }
        self.assertTrue(rs.waiver_still_active(fake, "review-1421"))
        self.assertFalse(rs.waiver_still_active(fake, "review-1500"))


class ManifestFreshCheckTests(unittest.TestCase):
    """Hermetic tests only (PG-1): live tree freshness is make ready, not check."""

    SCRIPT = ROOT / "scripts" / "check_manifest_fresh.py"

    def test_script_exists_and_mentions_adr(self) -> None:
        self.assertTrue(self.SCRIPT.is_file())
        text = self.SCRIPT.read_text(encoding="utf-8")
        self.assertIn("ADR 0014", text)
        self.assertIn("make hashes", text)
        self.assertIn("--root", text)

    def test_no_live_head_freshness_in_this_module(self) -> None:
        """Regression: foundation-tests must not require live MANIFEST==HEAD."""
        text = Path(__file__).read_text(encoding="utf-8")
        banned = "test_live_manifest" + "_is_fresh_at_head"
        self.assertNotIn("def " + banned, text)
        # Live enforcement is only `make ready` → manifest-fresh-check.

    def _git(self, cwd: Path, *args: str) -> None:
        proc = subprocess.run(
            ["git", *args],
            cwd=cwd,
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)

    def _init_repo(self, root: Path) -> None:
        self._git(root, "init")
        self._git(root, "config", "user.name", "pg1-test")
        self._git(root, "config", "user.email", "pg1-test@example.com")
        (root / "MANIFEST.json").write_text("{}\n", encoding="utf-8")
        (root / "SHA256SUMS").write_text("", encoding="utf-8")
        self._git(root, "add", "MANIFEST.json", "SHA256SUMS")
        self._git(root, "commit", "-m", "manifest tip")

    def _run_check(self, root: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [sys.executable, str(self.SCRIPT), "--root", str(root)],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )

    def test_temp_repo_fresh_at_head_ok(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._init_repo(root)
            proc = self._run_check(root)
            self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
            self.assertIn("OK", proc.stdout)

    def test_temp_repo_content_after_manifest_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._init_repo(root)
            (root / "payload.txt").write_text("drift\n", encoding="utf-8")
            self._git(root, "add", "payload.txt")
            self._git(root, "commit", "-m", "content after manifest")
            proc = self._run_check(root)
            self.assertEqual(proc.returncode, 1, proc.stdout)
            self.assertIn("FAIL", proc.stderr)
            self.assertIn("content commits after last MANIFEST", proc.stderr)

    def test_temp_repo_hash_only_after_ok(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._init_repo(root)
            (root / "SHA256SUMS").write_text("deadbeef  MANIFEST.json\n", encoding="utf-8")
            self._git(root, "add", "SHA256SUMS")
            self._git(root, "commit", "-m", "hash-only refresh companion")
            proc = self._run_check(root)
            self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
            self.assertIn("hash-only", proc.stdout)

    def test_non_git_directory_ok(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            proc = self._run_check(root)
            self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
            self.assertIn("not a git repository", proc.stdout)


class NixFallbackClearTests(unittest.TestCase):
    def test_clear_helper_removes_marker(self) -> None:
        install_path = ROOT / "scripts" / "jvm_module_install_nix.py"
        spec = importlib.util.spec_from_file_location(
            "jvm_install_under_test", install_path
        )
        assert spec is not None and spec.loader is not None
        install = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(install)

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            marker = root / "W0.3-NIX-OFFLINE-FALLBACK-ghc-jvm-rts.txt"
            marker.write_text("stale\n", encoding="utf-8")
            with mock.patch.object(install, "build_root", return_value=root):
                install._clear_fallback_marker("ghc-jvm-rts")
            self.assertFalse(marker.exists())


if __name__ == "__main__":
    unittest.main()
