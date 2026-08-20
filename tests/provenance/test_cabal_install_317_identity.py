#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first identity/CLI tests for cabal-install 3.17.0.1.

Run via make cabal-install-317-provenance, not make check, until green.
"""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from verify_cabal_install_317 import (  # noqa: E402
    EXPECTED_REV,
    EXPECTED_VERSION,
    MANIFEST,
    verify,
)


FAIL_EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T124450Z-0020-cabal-317-bootstrap-failure/measurements.json"
)
SUCCESS_EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T132044Z-0020-cabal-317-success/measurements.json"
)


class CabalInstall317IdentityTests(unittest.TestCase):
    def test_bootstrap_failure_evidence_is_alex_paths_getdatadir(self) -> None:
        record = json.loads(FAIL_EV.read_text(encoding="utf-8"))
        self.assertEqual(record["head"], "279ce90583861374cc51f0b7f5dff5390b337344")
        self.assertEqual(record["command"]["exit_status"], 1)
        self.assertEqual(record["command"]["network"], "disabled")
        self.assertEqual(record["facts"]["failure"]["package"], "alex-3.5.3.0")
        self.assertIn("getDataDir", record["facts"]["failure"]["error"])
        self.assertFalse(record["facts"]["native_ghc_nix_edited"])
        log = (FAIL_EV.parent / "nix-build.log").read_bytes()
        digest = __import__("hashlib").sha256(log).hexdigest()
        self.assertEqual(digest, record["facts"]["nix_build_log"]["sha256"])
        self.assertIn(b"getDataDir", log)

    def test_success_evidence_is_317_offline_with_both_flags(self) -> None:
        record = json.loads(SUCCESS_EV.read_text(encoding="utf-8"))
        self.assertEqual(record["head"], "049db669531f780c23b1789e3202354c060e8e07")
        self.assertEqual(record["command"]["exit_status"], 0)
        self.assertEqual(record["command"]["network"], "disabled")
        self.assertEqual(record["facts"]["binary"]["numeric_version"], "3.17.0.1")
        self.assertTrue(record["facts"]["binary"]["accepts_with_compiler"])
        self.assertTrue(record["facts"]["binary"]["accepts_with_build_compiler"])
        self.assertEqual(record["facts"]["first_compiled_unit"], "lib:Cabal-syntax")
        self.assertFalse(record["facts"]["log_contains_Building_alex"])
        self.assertFalse(record["facts"]["log_contains_does_not_export_getDataDir"])
        self.assertFalse(record["facts"]["native_ghc_nix_edited"])
        self.assertFalse(record["facts"]["native_ghc_build"])
        log = (SUCCESS_EV.parent / "nix-build.log").read_bytes()
        digest = __import__("hashlib").sha256(log).hexdigest()
        self.assertEqual(digest, record["facts"]["nix_build_log"]["sha256"])
        self.assertEqual(
            digest, "b230e23e0bafe4a5806699b26361028ce6fc3b9be77093994a8370ebd607f238"
        )
        self.assertIn(b"lib:Cabal-syntax", log)
        self.assertNotIn(b"does not export", log)
        self.assertNotIn(b"Building alex", log)

    def test_missing_manifest_fails_closed(self) -> None:
        missing = ROOT / "artifacts/cabal-install-317/does-not-exist.json"
        self.assertFalse(missing.is_file())
        errors = verify(missing)
        self.assertTrue(errors)
        self.assertTrue(any("missing artifact manifest" in e for e in errors))

    def test_matching_manifest_binds_binary_and_cli_flags(self) -> None:
        self.assertTrue(MANIFEST.is_file())
        errors = verify()
        self.assertEqual(errors, [])

    def test_wrong_version_is_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "manifest.json"
            fake_bin = Path(tmp) / "cabal"
            fake_bin.write_bytes(b"not-cabal")
            path.write_text(
                json.dumps(
                    {
                        "schema_version": 1,
                        "goal_id": "0020",
                        "cabal_src_rev": EXPECTED_REV,
                        "cabal_src_nar_hash": "sha256-7Xz2Cfwn/VPacFSK/blFela2lbfo+QN7luR51l6RLL0=",
                        "cabal_version": "3.16.1.0",
                        "nix_derivation": "cabal-install-317",
                        "nix_output_path": tmp,
                        "nix_output_hash": "sha256:not-real",
                        "binary_path": str(fake_bin),
                        "binary_sha256": "0" * 64,
                        "network": "disabled",
                        "build_offline": True,
                        "accepts_with_compiler": True,
                        "accepts_with_build_compiler": True,
                        "inputs": [
                            {"id": "cabal-src", "kind": "git", "identity": EXPECTED_REV}
                        ],
                    }
                ),
                encoding="utf-8",
            )
            errors = verify(path)
            self.assertTrue(any("cabal_version" in e for e in errors))

    def test_placeholder_source_rev_is_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "manifest.json"
            fake_bin = Path(tmp) / "cabal"
            fake_bin.write_bytes(b"not-cabal")
            path.write_text(
                json.dumps(
                    {
                        "schema_version": 1,
                        "goal_id": "0020",
                        "cabal_src_rev": "0" * 40,
                        "cabal_src_nar_hash": "sha256-7Xz2Cfwn/VPacFSK/blFela2lbfo+QN7luR51l6RLL0=",
                        "cabal_version": EXPECTED_VERSION,
                        "nix_derivation": "cabal-install-317",
                        "nix_output_path": tmp,
                        "nix_output_hash": "sha256:not-real",
                        "binary_path": str(fake_bin),
                        "binary_sha256": "0" * 64,
                        "network": "disabled",
                        "build_offline": True,
                        "accepts_with_compiler": True,
                        "accepts_with_build_compiler": True,
                        "inputs": [{"id": "cabal-src", "kind": "git", "identity": "0" * 40}],
                    }
                ),
                encoding="utf-8",
            )
            errors = verify(path)
            self.assertTrue(any("cabal_src_rev" in e for e in errors))


if __name__ == "__main__":
    unittest.main()
