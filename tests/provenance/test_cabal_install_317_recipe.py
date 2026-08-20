#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Recipe tests for offline cabal-install 3.17.0.1. No compiler/tool build."""
from __future__ import annotations

import base64
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NIX = ROOT / "nix/cabal-install-317.nix"
HACKAGE = ROOT / "nix/cabal-bootstrap-hackage.nix"
FLAKE = ROOT / "flake.nix"
MAKEFILE = ROOT / "Makefile"
PLAN = ROOT / "tests/provenance/fixtures/cabal-src/linux-9.8.4.json"
CABAL_HDR = ROOT / "tests/provenance/fixtures/cabal-src/cabal-install.cabal.header"
FLAG = ROOT / "tests/provenance/fixtures/cabal-src/Setup.with-build-compiler.fragment"
HELP_316 = ROOT / "oracle/0001/evidence/2026-08-20T120620Z-0020-ci-path-nix-failure/cabal-3.16.1.0-with-build-compiler.txt"


def sri(hexdigest: str) -> str:
    return "sha256-" + base64.b64encode(bytes.fromhex(hexdigest)).decode("ascii")


class CabalInstall317RecipeTests(unittest.TestCase):
    def test_flake_exposes_cabal_install_317_from_cabal_src(self) -> None:
        text = FLAKE.read_text(encoding="utf-8")
        self.assertIn("cabal-install-317", text)
        self.assertIn("./nix/cabal-install-317.nix", text)
        self.assertIn("cabal-317-bootstrap-sources", text)
        self.assertIn("cabalInstall317", text)
        self.assertNotIn("devx@", text)

    def test_makefile_offline_target(self) -> None:
        text = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("cabal-install-317-nix", text)
        self.assertIn("nix build .#cabal-install-317", text)
        self.assertIn("--offline", text)
        self.assertIn("cabal-install-317-provenance", text)
        self.assertIn("cabal-install-317-prefetch", text)
        self.assertIn("nix build .#cabal-317-bootstrap-sources", text)

    def test_derivation_is_offline_bootstrap_not_cabal_update(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("bootstrap/bootstrap.py", text)
        self.assertIn("--bootstrap-sources", text)
        self.assertIn("linux-9.8.4.json", text)
        self.assertIn('version = "3.17.0.1"', text)
        self.assertIn("01d053ac98e93b24f2f93234f0dbf185c63f1a88", text)
        self.assertNotIn("cabal update", text)
        self.assertNotIn("hackage.haskell.org/packages/archive", text)
        self.assertNotIn("GIT_COMMIT_ID", text)
        self.assertNotIn("devx@", text)
        self.assertNotIn("pkgs.git", text)
        self.assertIn("nativeBuildInputs", text)
        self.assertIn("bootstrapGhc", text)

    def test_derivation_does_not_patch_ghc_makefile(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertNotIn("STAGE1_CABAL_BUILD", text)
        self.assertNotIn("with-build-compiler=$(GHC0)", text)
        native = (ROOT / "nix/native-ghc.nix").read_text(encoding="utf-8")
        self.assertIn("USE_SYSTEM_CABAL=1", native)

    def test_bootstrap_hackage_hashes_match_plan_json(self) -> None:
        plan = json.loads(PLAN.read_text(encoding="utf-8"))
        nix = HACKAGE.read_text(encoding="utf-8")
        seen = set()
        for dep in plan["dependencies"]:
            if dep["source"] != "hackage":
                continue
            name = f"{dep['package']}-{dep['version']}"
            if name in seen:
                continue
            seen.add(name)
            self.assertIn(sri(dep["src_sha256"]), nix, name)
            self.assertIn(sri(dep["cabal_sha256"]), nix, name)
        self.assertGreaterEqual(len(seen), 20)

    def test_source_identity_is_3_17_0_1_from_01d053ac(self) -> None:
        header = CABAL_HDR.read_text(encoding="utf-8")
        self.assertIn("Version:            3.17.0.1", header)
        lock = json.loads((ROOT / "flake.lock").read_text(encoding="utf-8"))
        locked = lock["nodes"]["cabal-src"]["locked"]
        self.assertEqual(locked["rev"], "01d053ac98e93b24f2f93234f0dbf185c63f1a88")
        self.assertEqual(
            locked["narHash"],
            "sha256-7Xz2Cfwn/VPacFSK/blFela2lbfo+QN7luR51l6RLL0=",
        )

    def test_cli_fixtures_3_16_rejects_3_17_defines_with_build_compiler(self) -> None:
        help_316 = HELP_316.read_text(encoding="utf-8")
        self.assertIn("cabal-install version 3.16.1.0", help_316)
        self.assertIn("unrecognized 'build' option `--with-build-compiler=", help_316)
        self.assertIn("--with-compiler=PATH", help_316)
        flag = FLAG.read_text(encoding="utf-8")
        self.assertIn('["with-build-compiler", "with-build-hc"]', flag)


if __name__ == "__main__":
    unittest.main()
