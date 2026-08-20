#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Recipe tests: native GHC uses flake cabal-install-317 as Makefile CABAL.

No compiler build. Failing-first until native-ghc.nix and flake.nix are wired.
"""
from __future__ import annotations

import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NIX = ROOT / "nix/native-ghc.nix"
FLAKE = ROOT / "flake.nix"
MAKEFILE = ROOT / "Makefile"
CABAL_NIX = ROOT / "nix/cabal-install-317.nix"
CABAL_MANIFEST = ROOT / "artifacts/cabal-install-317/manifest.json"
STAGE1 = ROOT / "tests/provenance/fixtures/ghc-src/Makefile.stage1.fragment"
FAIL_316 = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T120620Z-0020-ci-path-nix-failure/cabal-3.16.1.0-with-build-compiler.txt"
)

FORBIDDEN_STORE = (
    "psw1xriwr6fj4pf91wych1kizc75dcdj",
    "dgrw15hw4pncxkw40jqi2z80791aygkr",
    "/nix/store/",
)

CABAL_REV = "01d053ac98e93b24f2f93234f0dbf185c63f1a88"
GHC_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"


def native_ghc_call_block(flake: str) -> str:
    match = re.search(
        r"native-ghc = pkgs\.callPackage \./nix/native-ghc\.nix \{.*?\n          \};",
        flake,
        re.S,
    )
    if not match:
        raise AssertionError("native-ghc callPackage block not found")
    return match.group(0)


class NativeGhcRecipeTests(unittest.TestCase):
    def test_makefile_documents_recipe_and_offline_compiler_targets(self) -> None:
        text = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("native-ghc-recipe", text)
        self.assertIn("tests.provenance.test_native_ghc_recipe", text)
        self.assertIn("native-ghc-nix", text)
        self.assertIn("nix build .#native-ghc", text)
        self.assertIn("--offline", text)

    def test_flake_passes_cabal_install_317_explicitly(self) -> None:
        flake = FLAKE.read_text(encoding="utf-8")
        block = native_ghc_call_block(flake)
        self.assertIn("cabalInstall317", block)
        self.assertNotIn("pkgs.cabal-install", block)
        self.assertIn("./nix/cabal-install-317.nix", flake)
        self.assertIn("cabal-install-317 = cabalInstall317", flake)

    def test_derivation_argument_is_cabalInstall317_not_nixpkgs_cabal(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertRegex(text, r"(?m)^  cabalInstall317,$")
        self.assertNotRegex(text, r"(?m)^  cabal-install,$")
        self.assertIn("${cabalInstall317}/bin/cabal", text)
        self.assertIn("nativeBuildInputs", text)
        self.assertIn("cabalInstall317", text.split("nativeBuildInputs", 1)[1].split("]", 1)[0])

    def test_does_not_hardcode_store_paths(self) -> None:
        for path in (NIX, FLAKE):
            text = path.read_text(encoding="utf-8")
            for needle in FORBIDDEN_STORE:
                self.assertNotIn(needle, text, path.name)

    def test_records_reviewed_cabal_input_identity(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("${cabalInstall317}/share/cabal-install-317/source.json", text)
        self.assertIn(CABAL_REV, text)
        self.assertIn("3.17.0.1", text)
        manifest = json.loads(CABAL_MANIFEST.read_text(encoding="utf-8"))
        self.assertEqual(manifest["cabal_src_rev"], CABAL_REV)
        self.assertEqual(manifest["cabal_version"], "3.17.0.1")
        cabal_nix = CABAL_NIX.read_text(encoding="utf-8")
        self.assertIn(CABAL_REV, cabal_nix)
        self.assertIn('version = "3.17.0.1"', cabal_nix)

    def test_keeps_ci_cache_hit_make_flags_and_srp_rewrite(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("QUIET=1", text)
        self.assertIn("DYNAMIC=0", text)
        self.assertIn("USE_SYSTEM_CABAL=1", text)
        self.assertIn("--offline", text)
        self.assertIn("patch-cabal-projects.py", text)
        self.assertIn("--cabal-src ${cabal-src}", text)
        self.assertIn("--hsc2hs-src ${hsc2hs-src}", text)
        self.assertIn("--hackage-security-src ${hackage-security-src}", text)
        self.assertIn("--hpc-bin-src ${hpc-bin-src}", text)
        self.assertIn("src = ghc-src", text)

    def test_does_not_patch_upstream_makefile_or_enable_git_or_network(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertNotIn("STAGE1_CABAL_BUILD", text)
        self.assertNotIn("with-build-compiler=$(GHC0)", text)
        self.assertNotIn("pkgs.git", text)
        self.assertIn("without cabal update", text)
        self.assertNotRegex(text, r"(?m)^\s*cabal update\b")
        self.assertNotIn("GIT_COMMIT_ID", text)
        self.assertNotIn("devx@", text)
        stage1 = STAGE1.read_text(encoding="utf-8")
        self.assertIn("--with-build-compiler=$(GHC0)", stage1)

    def test_parent_3_16_cli_failure_is_still_the_falsifier(self) -> None:
        help_316 = FAIL_316.read_text(encoding="utf-8")
        self.assertIn("cabal-install version 3.16.1.0", help_316)
        self.assertIn("unrecognized 'build' option `--with-build-compiler=", help_316)
        text = NIX.read_text(encoding="utf-8")
        self.assertNotIn("3.16.1.0", text)
        flake = FLAKE.read_text(encoding="utf-8")
        block = native_ghc_call_block(flake)
        self.assertIn("cabalInstall317", block)

    def test_ghc_src_pin_remains_2c2ebfa8(self) -> None:
        lock = json.loads((ROOT / "flake.lock").read_text(encoding="utf-8"))
        locked = lock["nodes"]["ghc-src"]["locked"]
        self.assertEqual(locked["rev"], GHC_REV)
        self.assertEqual(
            locked["narHash"],
            "sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=",
        )
        flake = FLAKE.read_text(encoding="utf-8")
        self.assertIn(GHC_REV, flake)


if __name__ == "__main__":
    unittest.main()
