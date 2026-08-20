#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Selected CI bootstrap path vs current Nix derivation. No compiler build."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CI = ROOT / "tests/provenance/fixtures/ghc-src/.github/workflows/ci.yml"
FRAG = ROOT / "tests/provenance/fixtures/ghc-src/Makefile.stable-cabal.fragment"
STAGE1 = ROOT / "tests/provenance/fixtures/ghc-src/Makefile.stage1.fragment"
NIX = ROOT / "nix/native-ghc.nix"
PLAN = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T115800Z-stable-ghc-ci-gap-map/measurements.json"
)
CI_PATH_FAIL = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T120620Z-0020-ci-path-nix-failure/measurements.json"
)


class CiBootstrapPathTests(unittest.TestCase):
    def test_ci_triggers_stable_ghc_9_14_not_ghc_9_14_branch(self) -> None:
        text = CI.read_text(encoding="utf-8")
        self.assertIn("stable-ghc-9.14", text)
        self.assertIn("branches: [stable-ghc-9.14, stable-master]", text)
        self.assertNotIn("branches: [ghc-9.14", text)

    def test_ci_compiler_build_is_make_not_hadrian(self) -> None:
        text = CI.read_text(encoding="utf-8")
        self.assertIn("make QUIET=1 DYNAMIC=", text)
        self.assertNotIn("hadrian", text.lower())

    def test_ci_darwin_matrix_is_ghc98(self) -> None:
        text = CI.read_text(encoding="utf-8")
        self.assertIn("plat: aarch64-darwin", text)
        self.assertIn("ghc: '98'", text)

    def test_use_system_cabal_skips_stage0_cabal_bootstrap(self) -> None:
        text = FRAG.read_text(encoding="utf-8")
        self.assertIn("ifeq (,$(USE_SYSTEM_CABAL))", text)
        self.assertIn("cabal-install:exe:cabal", text)
        self.assertIn("endif", text)

    def test_selected_path_plan_is_use_system_cabal_dynamic_0(self) -> None:
        plan = json.loads(PLAN.read_text(encoding="utf-8"))
        self.assertEqual(plan["authoritative_ghc_rev"], "2c2ebfa8a18a017f023d3681efc98e6731281abd")
        self.assertEqual(
            plan["facts"]["branches"]["stable-ghc-9.14"],
            "2c2ebfa8a18a017f023d3681efc98e6731281abd",
        )
        self.assertNotEqual(
            plan["facts"]["branches"]["ghc-9.14"],
            plan["authoritative_ghc_rev"],
        )
        args = plan["selected_path"]["make_args"]
        self.assertIn("USE_SYSTEM_CABAL=1", args)
        self.assertIn("DYNAMIC=0", args)
        self.assertIn("QUIET=1", args)

    def test_nix_derivation_follows_selected_ci_cache_hit_path(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("USE_SYSTEM_CABAL=1", text)
        self.assertIn("DYNAMIC=0", text)
        self.assertIn("QUIET=1", text)
        self.assertIn("--offline", text)
        self.assertIn("patch-cabal-projects.py", text)
        self.assertNotIn("GIT_COMMIT_ID", text)
        self.assertNotIn("devx@", text)
        self.assertNotIn("github:input-output-hk/devx", text)
        flake = (ROOT / "flake.nix").read_text(encoding="utf-8")
        self.assertIn("bootstrapGhc = pkgs.haskell.compiler.ghc984", flake)
        self.assertNotIn("devx@", flake)
        self.assertNotIn("github:input-output-hk/devx", flake)

    def test_ci_cache_is_stage0_cabal_binary_not_generic_cabal_install(self) -> None:
        text = CI.read_text(encoding="utf-8")
        self.assertIn("CABAL_CACHE_PATH: _build/cabal/bin", text)
        self.assertIn("Cache stage0 cabal binary", text)
        self.assertIn("hashFiles('cabal.project.stage0')", text)
        self.assertIn("USE_SYSTEM_CABAL=1", text)

    def test_stage1_always_passes_with_build_compiler(self) -> None:
        text = STAGE1.read_text(encoding="utf-8")
        self.assertIn("ifeq (,$(USE_SYSTEM_CABAL))", text)
        self.assertIn("cabal-install:exe:cabal", text)
        self.assertIn("STAGE1_CABAL_BUILD = \\", text)
        self.assertIn("--with-build-compiler=$(GHC0)", text)
        self.assertIn("$(STAGE1_CABAL_BUILD)", text)
        stage1_block = text.split("STAGE1_CABAL_BUILD", 1)[1]
        self.assertNotIn("USE_SYSTEM_CABAL", stage1_block)
        self.assertIn("CABAL      ?= $(BUILD_DIR)/cabal/bin/cabal$(EXE_EXT)", text)

    def test_ci_path_nix_build_was_falsified_by_with_build_compiler(self) -> None:
        record = json.loads(CI_PATH_FAIL.read_text(encoding="utf-8"))
        self.assertEqual(record["head"], "f950df4d192b97fcddd84cad2561a372829388f9")
        self.assertEqual(record["selected_path_result"], "falsified")
        self.assertEqual(
            record["facts"]["derivation"]["path"],
            "/nix/store/ipvf1gazcs6qi1hb0nv1cm464z94262p-ghc-jvm-native-oracle-9.14.drv",
        )
        self.assertEqual(
            record["facts"]["nix_build_log"]["sha256"],
            "33cc96126f7271f945e310d12911b6cedf63664930574a64323adf24590b155a",
        )
        self.assertIn("with-build-compiler", record["facts"]["stage1_error"]["stderr"])
        self.assertFalse(record["facts"]["git_commit_id_env_in_derivation"])
        self.assertIsNone(record["facts"]["artifacts_native_ghc_manifest"])
        self.assertEqual(record["facts"]["oracle_expected_0001"], "absent")
        self.assertFalse(
            record["facts"]["nixpkgs_cabal_install"]["build_help_has_with_build_compiler"]
        )
        log = (CI_PATH_FAIL.parent / "nix-build.log").read_bytes()
        digest = __import__("hashlib").sha256(log).hexdigest()
        self.assertEqual(digest, record["facts"]["nix_build_log"]["sha256"])


if __name__ == "__main__":
    unittest.main()
