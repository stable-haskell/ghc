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


class ManifestContractTests(unittest.TestCase):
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
