#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of CI 85750584380 stage1/stage2 Hackage solver inputs.

No compiler build. No Nix edit. Forbids treating alex 3.5.4.2 as GHC
stage1 and forbids replacing stage1 2.1.7/3.5.4.0 with stage2 2.1.5/3.5.2.0.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / "oracle/0001/evidence/2026-08-20T153310Z-0020-ci-solver-matrix"
NIX = ROOT / "nix/native-ghc.nix"
HACKAGE = ROOT / "nix/hackage-tarballs.nix"
CABAL317 = ROOT / "nix/cabal-install-317.nix"
FLAKE = ROOT / "flake.nix"
MAKEFILE = ROOT / "Makefile"
STAGE1 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage1"
STAGE2 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage2.common"
HPC_DEP = ROOT / "tests/provenance/fixtures/ghc-src/compiler.ghc.cabal.in.hpc.fragment"
FAIL = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T150456Z-0020-native-ghc-hpc-inject-happy-failure"
)


class CiSolverMatrixTests(unittest.TestCase):
    def test_matrix_records_stage1_index_closed_set(self) -> None:
        m = json.loads((EV / "matrix.json").read_text(encoding="utf-8"))
        self.assertEqual(m["ci"]["job_id"], 85750584380)
        self.assertFalse(m["derivation_edited"])
        self.assertFalse(m["compiled_native_ghc"])
        ids = m["stage1"]["index_download_closed_set"]
        self.assertEqual(
            ids,
            ["hpc-0.7.0.2", "happy-lib-2.1.7", "happy-2.1.7", "alex-3.5.4.0"],
        )
        by = {p["id"]: p for p in m["stage1"]["index_sourced_downloads"]}
        self.assertTrue(by["hpc-0.7.0.2"]["already_injected_stage1"])
        self.assertFalse(by["happy-2.1.7"]["already_injected_stage1"])
        self.assertFalse(by["alex-3.5.4.0"]["already_injected_stage1"])
        self.assertEqual(
            by["happy-2.1.7"]["tarball_sha256"],
            "9e390f0ab082d11d46598f6215b2f6e8253059721860f81082409091532d7e2a",
        )
        self.assertEqual(
            by["alex-3.5.4.0"]["tarball_sha256"],
            "a9ea70f2c4900e685312cf330d1fe955a3e8f00acd1328d463ae150481d28ade",
        )
        self.assertEqual(
            by["happy-lib-2.1.7"]["tarball_sha256"],
            "f625b2c4a3f2b5fafa3c560fa8757502cc8de83d9a84b2692fc943380900f269",
        )

    def test_extracted_cabal_hashes_and_ghc984_bounds(self) -> None:
        m = json.loads((EV / "matrix.json").read_text(encoding="utf-8"))
        by = {p["id"]: p for p in m["stage1"]["index_sourced_downloads"]}
        for name, pkg in [
            ("happy-2.1.7.cabal", "happy-2.1.7"),
            ("happy-lib-2.1.7.cabal", "happy-lib-2.1.7"),
            ("alex-3.5.4.0.cabal", "alex-3.5.4.0"),
        ]:
            path = EV / name
            digest = hashlib.sha256(path.read_bytes()).hexdigest()
            self.assertEqual(digest, by[pkg]["cabal_sha256"], name)
        happy = (EV / "happy-2.1.7.cabal").read_text(encoding="utf-8")
        self.assertIn("version:2.1.7", happy.replace(" ", ""))
        self.assertIn("happy-lib == 2.1.7", happy)
        self.assertIn("base >= 4.9 && < 5", happy)
        alex = (EV / "alex-3.5.4.0.cabal").read_text(encoding="utf-8")
        self.assertIn("version: 3.5.4.0", alex)
        self.assertIn("base >= 4.9 && < 5", alex)
        hpcdep = HPC_DEP.read_text(encoding="utf-8")
        self.assertIn("hpc        >= 0.6 && < 0.8", hpcdep)

    def test_alex_and_happy_versions_are_three_roles_not_one(self) -> None:
        m = json.loads((EV / "matrix.json").read_text(encoding="utf-8"))
        alex = {a["version"]: a for a in m["alex_reconciliation"]}
        self.assertTrue(alex["3.5.4.2"]["not_ghc_stage"])
        self.assertFalse(alex["3.5.4.0"]["not_ghc_stage"])
        self.assertFalse(alex["3.5.2.0"]["not_ghc_stage"])
        cabal317 = CABAL317.read_text(encoding="utf-8")
        self.assertIn("Pinned nixpkgs alex 3.5.4.2", cabal317)
        self.assertIn("  alex,", cabal317)
        stage1 = STAGE1.read_text(encoding="utf-8")
        self.assertNotIn("alex-", stage1)
        self.assertNotIn("happy-", stage1)
        stage2 = STAGE2.read_text(encoding="utf-8")
        self.assertIn("alex-3.5.2.0.tar.gz", stage2)
        self.assertIn("happy-2.1.5.tar.gz", stage2)
        self.assertIn("happy-lib-2.1.5.tar.gz", stage2)
        self.assertNotIn("alex-3.5.4.0", stage2)
        self.assertNotIn("happy-2.1.7", stage2)
        self.assertIn("active-repositories: :none", stage2)
        hackage = HACKAGE.read_text(encoding="utf-8")
        self.assertIn('"alex-3.5.2.0"', hackage)
        self.assertIn('"happy-2.1.5"', hackage)
        self.assertNotIn("alex-3.5.4.0", hackage)
        self.assertNotIn("happy-2.1.7", hackage)
        self.assertNotIn("happy-lib-2.1.7", hackage)

    def test_ci_plan_downloads_match_closed_set(self) -> None:
        plan = (EV / "ci-job-85750584380-stage1-plan-full.txt").read_text(
            encoding="utf-8"
        )
        digest = hashlib.sha256(
            (EV / "ci-job-85750584380-stage1-plan-full.txt").read_bytes()
        ).hexdigest()
        self.assertEqual(
            digest, "1452f5844579744dedd3e98250fd7ca3ad17d7c5649303b3c29203bd58d0d3db"
        )
        self.assertIn("build happy-lib-2.1.7", plan)
        self.assertIn("build happy-2.1.7 (exe:happy) (requires download & build)", plan)
        self.assertIn("build alex-3.5.4.0 (exe:alex) (requires download & build)", plan)
        self.assertIn("host hpc-0.7.0.2 (lib) (requires download & build)", plan)
        self.assertIn("Downloading  happy-2.1.7", plan)
        self.assertIn("Downloading  alex-3.5.4.0", plan)
        self.assertNotIn("hpc-bin", plan)
        slice_txt = (EV / "ci-job-85750584380-stage2-and-index-slice.txt").read_text(
            encoding="utf-8"
        )
        self.assertIn("alex-3.5.2.0.tar.gz", slice_txt)
        self.assertIn("happy-2.1.5.tar.gz", slice_txt)
        self.assertIn("host hpc-bin-0.69 (exe:hpc) (requires build)", slice_txt)
        self.assertIn("directory-ospath-streaming-0.3", slice_txt)

    def test_proposal_is_injection_not_index_and_is_not_executed(self) -> None:
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("P-STAGE1-INDEX-UNITS", proposal)
        self.assertIn("not executed", proposal.lower())
        self.assertIn("happy-2.1.7", proposal)
        self.assertIn("alex-3.5.4.0", proposal)
        self.assertIn("Do not collapse these", proposal)
        self.assertIn("synthetic `01-index`", proposal)
        m = json.loads((EV / "matrix.json").read_text(encoding="utf-8"))
        self.assertEqual(
            m["closed_world_analysis"]["stage2_packages_injection_replaces_index"][
                "verdict"
            ],
            "yes",
        )
        self.assertEqual(
            m["closed_world_analysis"]["stage1_packages_injection_replaces_index"][
                "verdict"
            ],
            "yes-if-closed-set-injected",
        )
        self.assertEqual(
            m["closed_world_analysis"]["hashed_01_index_necessary"]["verdict"],
            "not-for-this-closed-set",
        )

    def test_hpc_injection_and_empty_index_preserved_no_recipe_edit(self) -> None:
        nix = NIX.read_text(encoding="utf-8")
        self.assertIn("hpc-0.7.0.2.tar.gz", nix)
        self.assertIn(
            'tarfile.open("_build/packages/hackage.haskell.org/01-index.tar.gz", "w:gz").close()',
            nix,
        )
        self.assertNotIn("happy-2.1.7", nix)
        self.assertNotIn("alex-3.5.4.0", nix)
        self.assertNotIn("--allow-newer", nix)
        flake = FLAKE.read_text(encoding="utf-8")
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertNotIn("happy-2.1.7", flake)
        self.assertNotIn("alex-3.5.4.0", makefile)
        fail = json.loads((FAIL / "measurements.json").read_text(encoding="utf-8"))
        self.assertIn("happy:exe.happy", fail["facts"]["stage1_error"]["conflict"])


if __name__ == "__main__":
    unittest.main()
