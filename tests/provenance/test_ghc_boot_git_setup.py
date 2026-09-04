#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of ghc-boot-9.14 Custom Setup git / GIT_COMMIT_ID.

No compiler build. No Nix recipe edit. Forbids fake git stubs and
identity by GIT_COMMIT_ID label alone.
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
FLAKE = ROOT / "flake.nix"
MAKEFILE = ROOT / "Makefile"
EV = ROOT / "oracle/0001/evidence/2026-08-20T165748Z-0020-ghc-boot-git-setup"
FAIL = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T164636Z-0020-native-ghc-stage1-git-missing"
)
PIN = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
WRONG_WALKUP = "874594f2398b753817ba1cbce25f54327f09a698"


class GhcBootGitSetupTests(unittest.TestCase):
    def test_failure_log_is_cabal_6666_git_not_unknown_happy(self) -> None:
        record = json.loads((FAIL / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(record["head"], "4a021ae51079f321d5039771fb5678d988ffdfd4")
        self.assertEqual(record["facts"]["stage1_error"]["code"], "Cabal-6666")
        self.assertEqual(record["facts"]["stage1_error"]["package"], "host:ghc-boot-9.14")
        self.assertIn("git", record["facts"]["stage1_error"]["message"])
        self.assertTrue(record["facts"]["stage1_completed"]["happy-2.1.7"])
        self.assertTrue(record["facts"]["stage1_completed"]["alex-3.5.4.0"])
        self.assertFalse(record["facts"]["native_ghc_nix_contains_pkgs_git"])
        log = (FAIL / "nix-build.log").read_bytes()
        self.assertEqual(hashlib.sha256(log).hexdigest(), record["facts"]["nix_build_log"]["sha256"])
        self.assertIn(b"The program 'git' is required but it could not be found.", log)
        self.assertNotIn(b"Cabal-7107", log)
        self.assertNotIn(b"unknown package: build:ghc:happy", log)

    def test_cabal_in_is_custom_without_git_build_tool(self) -> None:
        cabal = (EV / "sources/ghc-boot.cabal.in").read_text(encoding="utf-8")
        self.assertIn("build-type:     Custom", cabal)
        self.assertNotIn("build-tool-depends", cabal)
        self.assertNotIn("git:git", cabal)
        self.assertIn("setup-depends:", cabal)
        self.assertIn("Cabal >= 1.6 && <3.18", cabal)
        digest = hashlib.sha256((EV / "sources/ghc-boot.cabal.in").read_bytes()).hexdigest()
        self.assertEqual(
            digest, "b7af2d8db9455fada6115abc06fd634d15da7025ecd27d773f9548799567f099"
        )

    def test_setup_hs_env_then_git_rev_parse_head_only(self) -> None:
        setup = (EV / "sources/Setup.hs").read_text(encoding="utf-8")
        self.assertIn('lookupEnv "GIT_COMMIT_ID"', setup)
        self.assertIn('requireProgram verbosity (simpleProgram "git")', setup)
        self.assertIn('getProgramOutput verbosity git ["rev-parse", "HEAD"]', setup)
        self.assertNotIn("GIT_COMMIT_ID file", setup)
        self.assertNotIn("readFile", setup)
        self.assertEqual(setup.count("rev-parse"), 1)
        self.assertIn('"-D GIT_COMMIT_ID=" ++ gitCommitId', setup)
        digest = hashlib.sha256((EV / "sources/Setup.hs").read_bytes()).hexdigest()
        self.assertEqual(
            digest, "1421a9bf52d42ff983a12a5d0b931f633abd6b556d723c776fbcbb2bd5d533c1"
        )

    def test_version_hs_quoted_literal_is_not_a_bind(self) -> None:
        version = (EV / "sources/Version.hs").read_text(encoding="utf-8")
        self.assertIn('cProjectGitCommitId   = "GIT_COMMIT_ID"', version)
        self.assertIn("#ifndef GIT_COMMIT_ID", version)
        self.assertNotIn("show cProjectGitCommitId", version)
        self.assertNotIn("xstr", version)

    def test_ci_checkout_has_git_ci_yml_does_not_set_env(self) -> None:
        ci = (EV / "sources/ci.yml").read_text(encoding="utf-8")
        self.assertIn("actions/checkout@v4", ci)
        self.assertIn('submodules: "recursive"', ci)
        self.assertNotIn("GIT_COMMIT_ID", ci)
        rel = (EV / "sources/reusable-release.yml").read_text(encoding="utf-8")
        self.assertIn("GIT_COMMIT_ID: ${{ github.sha }}", rel)
        conf = (EV / "sources/configure.ac").read_text(encoding="utf-8")
        self.assertNotIn("FP_SETUP_PROJECT_VERSION", conf)
        self.assertIn("ProjectVersion=\"9.14\"", conf)

    def test_experiment_cases_env_skip_walkup_and_stub(self) -> None:
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(meas["derivation_edited"])
        self.assertFalse(meas["compiled_native_ghc"])
        self.assertEqual(meas["proposal"], "P-GHCBOOT-GITENV")
        self.assertFalse(meas["proposal_executed"])
        self.assertIn(
            "The program 'git' is required but it could not be found.",
            (EV / "experiment/case1.err").read_text(encoding="utf-8"),
        )
        self.assertEqual(
            (EV / "experiment/case2.out").read_text(encoding="utf-8"),
            f"from-env:{PIN}\n",
        )
        self.assertIn(
            "fatal: not a git repository",
            (EV / "experiment/case3.err").read_text(encoding="utf-8"),
        )
        case4 = (EV / "experiment/case4.out").read_text(encoding="utf-8")
        self.assertIn(f"from-git:{WRONG_WALKUP}", case4)
        self.assertNotIn(PIN, case4)
        self.assertIn(
            "FAKE-NOT-A-COMMIT",
            (EV / "experiment/case5.out").read_text(encoding="utf-8"),
        )
        for name, digest in meas["facts"]["experiment_hashes"].items():
            path = EV / "experiment" / name
            self.assertEqual(hashlib.sha256(path.read_bytes()).hexdigest(), digest, name)

    def test_recipe_still_forbids_git_stub_and_label_identity(self) -> None:
        nix = NIX.read_text(encoding="utf-8")
        self.assertNotIn("pkgs.git", nix)
        self.assertIn("GIT_COMMIT_ID", nix)
        self.assertIn("ghcSrcRev", nix)
        self.assertNotIn(PIN, nix)
        self.assertNotIn("fakebin", nix)
        self.assertIn("--offline", nix)
        flake = FLAKE.read_text(encoding="utf-8")
        self.assertIn(PIN, flake)
        self.assertIn("ghcSrcRev = ghc-src.rev", flake)
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertNotIn("GIT_COMMIT_ID", makefile)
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

    def test_proposal_is_gitenv_not_stub_not_executed(self) -> None:
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("P-GHCBOOT-GITENV", proposal)
        self.assertIn("not executed", proposal.lower())
        self.assertIn("lookupEnv", proposal)
        self.assertIn("Do **not** add `pkgs.git`", proposal)
        self.assertIn("Fake git stub", proposal)
        self.assertIn("Identity by `--info`", proposal)
        self.assertIn("Falsifier", proposal)
        self.assertIn(PIN, proposal)


if __name__ == "__main__":
    unittest.main()
