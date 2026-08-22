#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Positive and negative tests for source/profile pin validation."""
from __future__ import annotations

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
VERIFY = ROOT / "scripts/verify_sources.py"
VALIDATE = ROOT / "scripts/validate_handoff.py"


class ManifestContractTests(unittest.TestCase):
    def test_handoff_validate_passes(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(VALIDATE)],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_canonical_history_since_review_146_has_no_forbidden_attribution(
        self,
    ) -> None:
        trailer = "Co-authored-by: Cursor <cursoragent@cursor.com>"
        base = subprocess.check_output(
            ["git", "rev-parse", "review-146^{commit}"],
            cwd=ROOT,
            text=True,
        ).strip()
        commits = subprocess.check_output(
            ["git", "rev-list", f"{base}..HEAD"],
            cwd=ROOT,
            text=True,
        ).splitlines()
        self.assertGreater(len(commits), 0)
        for commit in commits:
            body = subprocess.check_output(
                ["git", "log", "-1", "--format=%B", commit],
                cwd=ROOT,
                text=True,
            )
            self.assertNotIn(
                trailer,
                [line.strip() for line in body.splitlines()],
                msg=f"forbidden trailer in {commit}",
            )

    def test_flake_nix_hash_matches_handoff_manifest(self) -> None:
        import hashlib

        manifest = json.loads((ROOT / "MANIFEST.json").read_text(encoding="utf-8"))
        entries = {x["path"]: x for x in manifest["files"]}
        flake = ROOT / "flake.nix"
        rel = "flake.nix"
        self.assertIn(rel, entries)
        digest = hashlib.sha256(flake.read_bytes()).hexdigest()
        self.assertEqual(entries[rel]["sha256"], digest)
        self.assertEqual(entries[rel]["bytes"], flake.stat().st_size)

    def test_committed_manifest_passes_without_hash_requirement(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(VERIFY)],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_ghc_origin_is_stable_haskell(self) -> None:
        manifest = json.loads((ROOT / "sources/manifest.json").read_text(encoding="utf-8"))
        ghc = next(s for s in manifest["sources"] if s["id"] == "ghc-src")
        self.assertEqual(ghc["origin"], "https://github.com/stable-haskell/ghc")
        self.assertEqual(ghc["rev"], "2c2ebfa8a18a017f023d3681efc98e6731281abd")
        self.assertTrue(ghc["immutable"])

    def test_skip_dir_names_use_relative_parts(self) -> None:
        names = {".worktrees", ".cache"}
        root = Path("/tmp/.worktrees/review")
        tracked = root / "README.md"
        skipped = root / ".cache" / "x"
        self.assertFalse(any(part in names for part in tracked.relative_to(root).parts))
        self.assertTrue(any(part in names for part in skipped.relative_to(root).parts))
        self.assertTrue(any(part in names for part in tracked.parts))

    def test_flake_lock_gitlab_owner_fails(self) -> None:
        lock = json.loads((ROOT / "flake.lock").read_text(encoding="utf-8"))
        lock["nodes"]["ghc-src"]["locked"]["owner"] = "ghc"
        lock["nodes"]["ghc-src"]["locked"]["type"] = "gitlab"
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            (tmp_path / "sources").mkdir()
            (tmp_path / "profiles").mkdir()
            (tmp_path / "schemas").mkdir()
            (tmp_path / "scripts").mkdir()
            (tmp_path / "sources/manifest.json").write_bytes(
                (ROOT / "sources/manifest.json").read_bytes()
            )
            (tmp_path / "profiles/initial-profile.json").write_bytes(
                (ROOT / "profiles/initial-profile.json").read_bytes()
            )
            for name in ("source-manifest.schema.json", "profile.schema.json"):
                (tmp_path / "schemas" / name).write_bytes(
                    (ROOT / "schemas" / name).read_bytes()
                )
            (tmp_path / "scripts/verify_sources.py").write_bytes(VERIFY.read_bytes())
            (tmp_path / "flake.lock").write_text(json.dumps(lock), encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, str(tmp_path / "scripts/verify_sources.py"), "--require-hashes"],
                cwd=tmp_path,
                capture_output=True,
                text=True,
            )
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("github:stable-haskell/ghc", proc.stderr)

    def test_gitlab_ghc_origin_is_forbidden(self) -> None:
        manifest = json.loads((ROOT / "sources/manifest.json").read_text(encoding="utf-8"))
        self.assertTrue(
            any("gitlab.haskell.org/ghc/ghc" in item for item in manifest["forbidden_origins"])
        )

    def test_hash_mismatch_fails_closed(self) -> None:
        manifest = json.loads((ROOT / "sources/manifest.json").read_text(encoding="utf-8"))
        for src in manifest["sources"]:
            if src.get("flake_input") == "ghc-src":
                src["nar_hash"] = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="
                src["rev"] = "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef"
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            (tmp_path / "sources").mkdir()
            (tmp_path / "profiles").mkdir()
            (tmp_path / "schemas").mkdir()
            (tmp_path / "scripts").mkdir()
            (tmp_path / "sources/manifest.json").write_text(
                json.dumps(manifest), encoding="utf-8"
            )
            (tmp_path / "profiles/initial-profile.json").write_text(
                (ROOT / "profiles/initial-profile.json").read_text(encoding="utf-8"),
                encoding="utf-8",
            )
            for name in ("source-manifest.schema.json", "profile.schema.json"):
                (tmp_path / "schemas" / name).write_text(
                    (ROOT / "schemas" / name).read_text(encoding="utf-8"),
                    encoding="utf-8",
                )
            (tmp_path / "scripts/verify_sources.py").write_text(
                VERIFY.read_text(encoding="utf-8"), encoding="utf-8"
            )
            lock = {
                "nodes": {
                    "ghc-src": {
                        "locked": {
                            "rev": "2c2ebfa8a18a017f023d3681efc98e6731281abd",
                            "narHash": "sha256-BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB=",
                        }
                    }
                }
            }
            (tmp_path / "flake.lock").write_text(json.dumps(lock), encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, str(tmp_path / "scripts/verify_sources.py"), "--require-hashes"],
                cwd=tmp_path,
                capture_output=True,
                text=True,
            )
            self.assertNotEqual(proc.returncode, 0, proc.stdout)
            self.assertIn("FAILED", proc.stderr)

    def test_cabal_index_state_is_classified_not_used(self) -> None:
        manifest = json.loads((ROOT / "sources/manifest.json").read_text(encoding="utf-8"))
        idx = next(s for s in manifest["sources"] if s["id"] == "cabal-index-state")
        self.assertEqual(idx["classification"], "not-used")
        self.assertEqual(idx["kind"], "cabal-index-state")
        self.assertIsNone(idx["nar_hash"])
        self.assertIsNone(idx["sha256"])
        self.assertIn("not-used", idx["role"])
        notes = idx["notes"].lower()
        self.assertIn("does not consume", notes)
        self.assertIn("active-repositories: :none", idx["notes"])
        self.assertIn("stage1", notes)
        self.assertIn("stage2", notes)

    def test_empty_01_index_stamp_is_hashed_empty_tar(self) -> None:
        import hashlib
        import io
        import tarfile

        manifest = json.loads((ROOT / "sources/manifest.json").read_text(encoding="utf-8"))
        stamp = next(s for s in manifest["sources"] if s["id"] == "empty-01-index-stamp")
        self.assertEqual(stamp["kind"], "empty-archive-stamp")
        self.assertEqual(stamp["classification"], "makefile-stamp")
        buf = io.BytesIO()
        with tarfile.open(fileobj=buf, mode="w") as tar:
            pass
        actual = buf.getvalue()
        self.assertEqual(len(actual), 10240)
        self.assertEqual(actual, b"\0" * 10240)
        digest = hashlib.sha256(actual).hexdigest()
        self.assertEqual(
            digest,
            "84ff92691f909a05b224e1c56abb4864f01b4f8e3c854e4bb4c7baf1d3f6d652",
        )
        self.assertEqual(stamp["sha256"], digest)
        self.assertIsNone(stamp["nar_hash"])
        with tarfile.open(fileobj=io.BytesIO(actual), mode="r") as tar:
            self.assertEqual(tar.getnames(), [])

    def test_used_cabal_index_state_without_hash_fails_closed(self) -> None:
        manifest = json.loads((ROOT / "sources/manifest.json").read_text(encoding="utf-8"))
        for src in manifest["sources"]:
            if src["id"] == "cabal-index-state":
                src.pop("classification", None)
                src["role"] = "cabal-hackage-index"
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            (tmp_path / "sources").mkdir()
            (tmp_path / "profiles").mkdir()
            (tmp_path / "schemas").mkdir()
            (tmp_path / "scripts").mkdir()
            (tmp_path / "sources/manifest.json").write_text(
                json.dumps(manifest), encoding="utf-8"
            )
            (tmp_path / "profiles/initial-profile.json").write_bytes(
                (ROOT / "profiles/initial-profile.json").read_bytes()
            )
            for name in ("source-manifest.schema.json", "profile.schema.json"):
                (tmp_path / "schemas" / name).write_bytes(
                    (ROOT / "schemas" / name).read_bytes()
                )
            (tmp_path / "scripts/verify_sources.py").write_bytes(VERIFY.read_bytes())
            (tmp_path / "flake.lock").write_bytes((ROOT / "flake.lock").read_bytes())
            proc = subprocess.run(
                [sys.executable, str(tmp_path / "scripts/verify_sources.py"), "--require-hashes"],
                cwd=tmp_path,
                capture_output=True,
                text=True,
            )
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("not-used", proc.stderr)

    def test_forbidden_gitlab_origin_in_source_entry_fails(self) -> None:
        manifest = json.loads((ROOT / "sources/manifest.json").read_text(encoding="utf-8"))
        for src in manifest["sources"]:
            if src["id"] == "ghc-src":
                src["origin"] = "https://gitlab.haskell.org/ghc/ghc.git"
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            (tmp_path / "sources").mkdir()
            (tmp_path / "profiles").mkdir()
            (tmp_path / "schemas").mkdir()
            (tmp_path / "scripts").mkdir()
            (tmp_path / "sources/manifest.json").write_text(
                json.dumps(manifest), encoding="utf-8"
            )
            (tmp_path / "profiles/initial-profile.json").write_text(
                (ROOT / "profiles/initial-profile.json").read_text(encoding="utf-8"),
                encoding="utf-8",
            )
            for name in ("source-manifest.schema.json", "profile.schema.json"):
                (tmp_path / "schemas" / name).write_text(
                    (ROOT / "schemas" / name).read_text(encoding="utf-8"),
                    encoding="utf-8",
                )
            (tmp_path / "scripts/verify_sources.py").write_text(
                VERIFY.read_text(encoding="utf-8"), encoding="utf-8"
            )
            proc = subprocess.run(
                [sys.executable, str(tmp_path / "scripts/verify_sources.py")],
                cwd=tmp_path,
                capture_output=True,
                text=True,
            )
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("forbidden origin", proc.stderr)


if __name__ == "__main__":
    unittest.main()
