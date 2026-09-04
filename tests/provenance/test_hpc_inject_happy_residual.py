#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of the hpc-inject native GHC failure: unknown happy.

No compiler build. Records that the prior hpc/directory Cabal-7107 is
absent and stage1 next failed on build:ghc:happy:exe.happy.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

def _goal_0001_status() -> str:
    """Goal 0001's lifecycle status, read from machine-readable truth."""
    state = json.loads(
        (ROOT / "state/goal-state.json").read_text(encoding="utf-8")
    )
    return next(g["status"] for g in state["goals"] if g["id"] == "0001")

NIX = ROOT / "nix/native-ghc.nix"
HACKAGE = ROOT / "nix/hackage-tarballs.nix"
FAIL = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T150456Z-0020-native-ghc-hpc-inject-happy-failure"
)
PRIOR = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T141229Z-0020-native-ghc-cabal317-stage1-failure"
)
CI_PLAN = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T142200Z-0020-cabal-7107-hpc-directory/ci-job-85750584380-stage1-plan.txt"
)
HPC_DEP = ROOT / "tests/provenance/fixtures/ghc-src/compiler.ghc.cabal.in.hpc.fragment"
STAGE1 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage1"


class HpcInjectHappyResidualTests(unittest.TestCase):
    def test_failure_log_is_unknown_happy_not_installed_hpc(self) -> None:
        record = json.loads((FAIL / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(record["head"], "9afa3866ab793fa203ba0ef9e0a31e5e67f374a3")
        self.assertEqual(record["command"]["exit_status"], 1)
        self.assertEqual(record["command"]["network"], "disabled")
        self.assertFalse(record["command"]["timeout_reached"])
        self.assertEqual(record["facts"]["stage1_error"]["code"], "Cabal-7107")
        self.assertIn("happy:exe.happy", record["facts"]["stage1_error"]["conflict"])
        self.assertFalse(record["facts"]["stage1_error"]["log_contains_installed_hpc_0700"])
        self.assertFalse(record["facts"]["second_compiler_build"])
        self.assertEqual(record["facts"]["oracle_expected_0001"], "absent")
        self.assertIsNone(record["facts"]["artifacts_native_ghc_manifest"])
        log = (FAIL / "nix-build.log").read_bytes()
        digest = hashlib.sha256(log).hexdigest()
        self.assertEqual(digest, record["facts"]["nix_build_log"]["sha256"])
        self.assertEqual(
            digest, "d5786a081d9224c178f8ce7e0db5cf1eb3f66c0e4a394b834cb26e7a9f9a965c"
        )
        self.assertIn(b"Cabal-7107", log)
        self.assertIn(b"unknown package: build:ghc:happy:exe.happy", log)
        self.assertIn(b"--with-build-compiler=", log)
        self.assertIn(b"repository 'hackage.haskell.org' will be", log)
        self.assertIn(b"empty.", log)
        self.assertNotIn(b"host:installed:hpc-0.7.0.0", log)
        self.assertNotIn(b"directory-1.3.8.5", log)
        self.assertNotIn(b"hpc-bin", log)
        self.assertNotIn(b"--allow-newer", log)
        self.assertNotIn(b"unrecognized 'build' option", log)

    def test_prior_hpc_directory_failure_is_still_the_parent_falsifier(self) -> None:
        prior = json.loads((PRIOR / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(prior["facts"]["stage1_error"]["code"], "Cabal-7107")
        self.assertIn("hpc-0.7.0.0", prior["facts"]["stage1_error"]["conflict"])
        plog = (PRIOR / "nix-build.log").read_bytes()
        self.assertIn(b"host:installed:hpc-0.7.0.0", plog)
        self.assertNotIn(b"happy:exe.happy", plog)

    def test_ci_and_cabal_metadata_still_distinguish_hpc_from_happy(self) -> None:
        plan = CI_PLAN.read_text(encoding="utf-8")
        self.assertIn("host hpc-0.7.0.2 (lib) (requires download & build)", plan)
        self.assertIn("build happy-2.1.7 (exe:happy) (requires download & build)", plan)
        self.assertIn("build alex-3.5.4.0 (exe:alex) (requires download & build)", plan)
        dep = HPC_DEP.read_text(encoding="utf-8")
        self.assertIn("hpc        >= 0.6 && < 0.8", dep)
        stage1 = STAGE1.read_text(encoding="utf-8")
        self.assertNotIn("hpc-0.7.0.2", stage1)
        self.assertNotIn("happy-", stage1)
        self.assertNotIn("alex-", stage1)
        hackage = HACKAGE.read_text(encoding="utf-8")
        self.assertIn('"happy-2.1.5"', hackage)
        self.assertIn('"alex-3.5.2.0"', hackage)
        self.assertIn("happy-2.1.7", hackage)
        self.assertIn("alex-3.5.4.0", hackage)

    def test_recipe_still_forbids_index_allow_newer_hide_and_makefile_patch(self) -> None:
        nix = NIX.read_text(encoding="utf-8")
        self.assertIn("hpc-0.7.0.2.tar.gz", nix)
        self.assertIn(
            'tarfile.open("_build/packages/hackage.haskell.org/01-index.tar.gz", "w:gz").close()',
            nix,
        )
        self.assertNotIn("--allow-newer", nix)
        self.assertNotIn("hide-installed", nix)
        self.assertNotIn("STAGE1_CABAL_BUILD", nix)
        self.assertNotIn("hpc/0.7.0.2/hpc.cabal", nix)
        # 2026-09-04: was an unconditional absence assertion. That pinned a
        # historical fact about Goal 0020 -- which was forbidden from capturing
        # Goal 0001's oracle corpus -- as a live invariant. Goal 0020 is
        # complete; capturing that corpus is Goal 0001 implementation step 3
        # and the prerequisite for its E2/E4 experiments, so the unconditional
        # form blocked the work it was never meant to block. Generalised to the
        # invariant: the corpus may exist only once Goal 0001 has started. A
        # premature capture (0001 ready or blocked) still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse((ROOT / "oracle/expected/0001").is_dir())
        self.assertTrue((ROOT / "artifacts/native-ghc/manifest.json").is_file())


if __name__ == "__main__":
    unittest.main()
