#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of Cabal-7107: hpc library vs directory, empty index.

No compiler build. Distinguishes hpc (library) from hpc-bin (exe).
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
STAGE1 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage1"
STAGE2 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage2.common"
COMMON = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.common.index-state"
HPC_DEP = ROOT / "tests/provenance/fixtures/ghc-src/compiler.ghc.cabal.in.hpc.fragment"
HACKAGE = ROOT / "nix/hackage-tarballs.nix"
NIX = ROOT / "nix/native-ghc.nix"
FAIL = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T141229Z-0020-native-ghc-cabal317-stage1-failure"
)
INV = ROOT / "oracle/0001/evidence/2026-08-20T142200Z-0020-cabal-7107-hpc-directory"
SOURCES = ROOT / "sources/manifest.json"


class Cabal7107HpcTests(unittest.TestCase):
    def test_stage1_lists_directory_not_hpc_library_or_hpc_bin(self) -> None:
        stage1 = STAGE1.read_text(encoding="utf-8")
        self.assertIn("directory-1.3.10.0.tar.gz", stage1)
        self.assertNotIn("hpc-0.7.0.2", stage1)
        self.assertNotIn("hpc-bin", stage1)
        self.assertIn("allow-newer: directory:*", stage1)
        self.assertIn("import: cabal.project.common", stage1)

    def test_stage2_lists_hpc_library_and_hpc_bin_srp(self) -> None:
        stage2 = STAGE2.read_text(encoding="utf-8")
        self.assertIn("hpc-0.7.0.2.tar.gz", stage2)
        self.assertIn("https://github.com/stable-haskell/hpc-bin.git", stage2)
        self.assertIn("5923da3fe77993b7afc15b5163cffcaa7da6ecf5", stage2)
        self.assertIn("active-repositories: :none", stage2)

    def test_compiler_depends_on_hpc_library_not_hpc_bin(self) -> None:
        dep = HPC_DEP.read_text(encoding="utf-8")
        self.assertIn("hpc        >= 0.6 && < 0.8", dep)
        self.assertNotIn("hpc-bin", dep)

    def test_common_index_state_is_2025_10_26(self) -> None:
        common = COMMON.read_text(encoding="utf-8")
        self.assertEqual(common.strip(), "index-state: 2025-10-26T19:17:08Z")
        sources = json.loads(SOURCES.read_text(encoding="utf-8"))
        idx = next(s for s in sources["sources"] if s["id"] == "cabal-index-state")
        self.assertEqual(idx["version"], "2025-10-26T19:17:08Z")
        self.assertEqual(idx["classification"], "not-used")
        self.assertIsNone(idx["nar_hash"])
        self.assertIsNone(idx["sha256"])
        self.assertNotEqual(idx["role"], "cabal-hackage-index")

    def test_hpc_0702_is_already_hashed_bsd3_and_accepts_directory_13100(self) -> None:
        nix = HACKAGE.read_text(encoding="utf-8")
        self.assertIn('"hpc-0.7.0.2"', nix)
        self.assertIn("17dnfs7wllcivxyl49gqn9xj1q94l43sbk57x8b690yjxh5ki0gh", nix)
        cabal = (INV / "hpc-0.7.0.2.cabal").read_text(encoding="utf-8")
        self.assertIn("name:         hpc", cabal)
        self.assertIn("version:      0.7.0.2", cabal)
        self.assertIn("license:      BSD-3-Clause", cabal)
        self.assertIn("directory  >= 1.1   && < 1.4", cabal)
        self.assertNotIn("hpc-bin", cabal)

    def test_native_ghc_still_writes_empty_01_index(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn(
            'tarfile.open("_build/packages/hackage.haskell.org/01-index.tar.gz", "w:gz").close()',
            text,
        )
        self.assertIn("without cabal update", text)

    def test_failed_log_is_installed_hpc_0700_vs_directory_13100(self) -> None:
        record = json.loads((FAIL / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(record["facts"]["stage1_error"]["code"], "Cabal-7107")
        self.assertTrue(record["facts"]["stage1_error"]["empty_hackage_index_warning"])
        log = (FAIL / "nix-build.log").read_bytes()
        digest = hashlib.sha256(log).hexdigest()
        self.assertEqual(digest, record["facts"]["nix_build_log"]["sha256"])
        self.assertIn(b"host:installed:hpc-0.7.0.0", log)
        self.assertIn(b"host:source:directory-1.3.10.0", log)
        self.assertIn(b"directory-1.3.8.5", log)
        self.assertIn(b"repository 'hackage.haskell.org' will be", log)
        self.assertIn(b"empty.", log)
        self.assertNotIn(b"hpc-bin", log)
        self.assertNotIn(b"hpc-0.7.0.2", log)

    def test_ci_stage1_selected_hpc_0702_library_not_hpc_bin(self) -> None:
        plan = (INV / "ci-job-85750584380-stage1-plan.txt").read_text(encoding="utf-8")
        self.assertIn("host hpc-0.7.0.2 (lib) (requires download & build)", plan)
        self.assertIn("host directory-1.3.10.0 (lib) (requires build)", plan)
        self.assertIn("Downloading  hpc-0.7.0.2", plan)
        self.assertNotIn("hpc-bin", plan)
        self.assertNotIn("hpc-0.7.0.0", plan)
        meas = json.loads((INV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(meas["derivation_edited"])
        self.assertFalse(meas["compiled_native_ghc"])
        self.assertEqual(
            meas["facts"]["ci_job_85750584380"]["stage1_host_hpc"],
            "host hpc-0.7.0.2 (lib) (requires download & build)",
        )
        hpc_bin = next(
            s for s in json.loads(SOURCES.read_text(encoding="utf-8"))["sources"]
            if s["id"] == "hpc-bin-src"
        )
        self.assertEqual(hpc_bin["rev"], "5923da3fe77993b7afc15b5163cffcaa7da6ecf5")
        self.assertEqual(hpc_bin["license"], "BSD-3-Clause")

    def test_invalidated_uncommitted_review_is_recorded_and_not_authoritative(self) -> None:
        record = json.loads((INV / "invalidated-review.json").read_text(encoding="utf-8"))
        self.assertEqual(record["subagent_id"], "01a01f90-5f42-7a62-aa83-fa4075668b61")
        self.assertEqual(record["status"], "cancelled-invalid")
        self.assertTrue(record["do_not_use"])
        self.assertTrue(record["not_authoritative"])
        self.assertIsNone(record["report"])
        self.assertIsNone(record["lease"])
        self.assertEqual(record["isolation"], "none")
        self.assertIn("uncommitted", record["reason"])

    def test_proposal_forbids_allow_newer_hide_installed_and_upstream_patch(self) -> None:
        proposal = (INV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("P-HPC-INDEX", proposal)
        self.assertIn("not executed", proposal.lower())
        self.assertIn("Do **not** add `--allow-newer`", proposal)
        self.assertIn("hide installed `hpc`", proposal)
        self.assertIn("hpc-bin", proposal)
        nix = NIX.read_text(encoding="utf-8")
        self.assertIn("01-index.tar.gz", nix)
        self.assertIn("hpc-0.7.0.2", nix)
        self.assertNotIn("hpc/0.7.0.2/hpc.cabal", nix)
        self.assertNotIn("--allow-newer", nix)
        self.assertNotIn("hide-installed", nix)


if __name__ == "__main__":
    unittest.main()
