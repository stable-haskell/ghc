#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0020 provenance tests. Run via make native-ghc-provenance, not make check, until green."""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from verify_native_ghc_provenance import (  # noqa: E402
    MANIFEST,
    OracleGhcError,
    PLACEHOLDER,
    placeholder_is_sole_bind,
    resolve_oracle_ghc,
    verify,
)


class NativeGhcProvenanceTests(unittest.TestCase):
    def test_missing_manifest_fails_closed(self) -> None:
        errors = verify(Path("/no-such-native-ghc-manifest.json"))
        self.assertTrue(errors)
        self.assertTrue(any("missing artifact manifest" in e for e in errors))

    def test_committed_manifest_binds_binary(self) -> None:
        self.assertTrue(MANIFEST.is_file())
        self.assertEqual(verify(), [])
        bound = Path(json.loads(MANIFEST.read_text(encoding="utf-8"))["binary_path"])
        self.assertEqual(resolve_oracle_ghc(), bound)
        self.assertEqual(resolve_oracle_ghc(override=bound), bound)
        with self.assertRaises(OracleGhcError) as ctx:
            resolve_oracle_ghc(override=ROOT / ".cache/ghc-native/src/_build/dist/bin/ghc")
        self.assertIn(".cache/ghc-native", str(ctx.exception))

    def test_placeholder_alone_is_not_a_bind(self) -> None:
        self.assertTrue(
            placeholder_is_sole_bind(
                {
                    "project_git_commit_id": PLACEHOLDER,
                    "binary_sha256": "",
                    "nix_output_hash": "",
                    "ghc_rev": "",
                    "ghc_nar_hash": "",
                }
            )
        )
        self.assertFalse(
            placeholder_is_sole_bind(
                {
                    "project_git_commit_id": PLACEHOLDER,
                    "binary_sha256": "a" * 64,
                    "nix_output_hash": "sha256:1",
                    "ghc_rev": "2c2ebfa8a18a017f023d3681efc98e6731281abd",
                    "ghc_nar_hash": "sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=",
                }
            )
        )

    def test_mismatched_hash_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "manifest.json"
            fake_bin = Path(tmp) / "ghc"
            fake_bin.write_bytes(b"not-a-compiler")
            sources = json.loads((ROOT / "sources/manifest.json").read_text(encoding="utf-8"))
            ghc = next(s for s in sources["sources"] if s["id"] == "ghc-src")
            path.write_text(
                json.dumps(
                    {
                        "schema_version": 1,
                        "goal_id": "0020",
                        "ghc_rev": ghc["rev"],
                        "ghc_nar_hash": ghc["nar_hash"],
                        "nix_derivation": "native-ghc",
                        "nix_output_path": str(tmp),
                        "nix_output_hash": "sha256:not-real",
                        "binary_path": str(fake_bin),
                        "binary_sha256": "0" * 64,
                        "network": "disabled",
                        "build_offline": True,
                        "project_git_commit_id": PLACEHOLDER,
                        "inputs": [{"id": "ghc-src", "kind": "git", "identity": ghc["rev"]}],
                    }
                ),
                encoding="utf-8",
            )
            errors = verify(path)
            self.assertTrue(any("sha256 mismatch" in e or "binary missing" in e for e in errors))


if __name__ == "__main__":
    unittest.main()
