#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of alex-3.5.3.0 Paths_alex under nixpkgs Cabal 3.10."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / "oracle/0001/evidence/2026-08-20T125749Z-0020-alex-3530-paths-experiment"
PLAN = ROOT / "tests/provenance/fixtures/cabal-src/linux-9.8.4.json"
NIX_CABAL = ROOT / "nix/cabal-install-317.nix"
NIX_GHC = ROOT / "nix/native-ghc.nix"


class Alex3530PathsTests(unittest.TestCase):
    def test_generated_paths_omits_getdatadir_via_nixpkgs_cabal_patch(self) -> None:
        paths = (EV / "Paths_alex.hs").read_text(encoding="utf-8")
        self.assertIn("nixpkgs-specific patch to Cabal", paths)
        self.assertIn("getDataDir", paths)  # named in the WARNING
        self.assertNotIn("getDataDir ::", paths)
        self.assertIn("getBinDir", paths)
        self.assertIn("version", paths)
        exports = paths.split("(", 1)[1].split(") where", 1)[0]
        self.assertNotIn("getDataDir", exports)
        main = (EV / "Main.hs.import").read_text(encoding="utf-8")
        self.assertIn("getDataDir", main)
        cabal = (EV / "alex.cabal").read_text(encoding="utf-8")
        self.assertIn("data-dir: data/", cabal)
        self.assertIn("data-files:", cabal)

    def test_alex_is_cabal_syntax_build_tool_not_library_dep(self) -> None:
        snippet = (EV / "Cabal-syntax.build-tool-depends").read_text(encoding="utf-8")
        self.assertIn("build-tool-depends:", snippet)
        self.assertIn("alex:alex", snippet)
        self.assertIn("< 3.5.4.1 || > 3.5.4.1", snippet)
        plan = json.loads(PLAN.read_text(encoding="utf-8"))
        alex = next(d for d in plan["dependencies"] if d["package"] == "alex")
        self.assertEqual(alex["component"], "exe:alex")
        self.assertEqual(alex["version"], "3.5.3.0")
        self.assertFalse(any(d["package"] == "happy" for d in plan["dependencies"]))

    def test_proposal_is_tool_not_source_patch_and_not_executed(self) -> None:
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(meas["proposal"]["not_executed"])
        self.assertTrue(meas["proposal"]["do_not_patch_generated_paths"])
        self.assertTrue(meas["proposal"]["do_not_patch_alex_source"])
        self.assertTrue(meas["proposal"]["do_not_patch_ghc_makefile"])
        self.assertEqual(meas["proposal"]["id"], "P-ALEX-TOOL")
        self.assertIn("3.5.4.2", meas["proposal"]["statement"])
        self.assertFalse(meas["protected"]["cabal_install_317_nix_edited"])
        self.assertFalse(meas["protected"]["native_ghc_nix_edited"])
        # recipe still uses bootstrap.py (not yet changed)
        self.assertIn("bootstrap.py", NIX_CABAL.read_text(encoding="utf-8"))
        self.assertIn("USE_SYSTEM_CABAL=1", NIX_GHC.read_text(encoding="utf-8"))

    def test_build_log_and_hashes_match(self) -> None:
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        digest = __import__("hashlib").sha256((EV / "Paths_alex.hs").read_bytes()).hexdigest()
        self.assertEqual(digest, meas["facts"]["paths_alex_sha256"])
        cabal_digest = __import__("hashlib").sha256((EV / "alex.cabal").read_bytes()).hexdigest()
        self.assertEqual(cabal_digest, meas["facts"]["alex_cabal_sha256"])
        err = (EV / "build.stderr").read_text(encoding="utf-8")
        self.assertIn("does not export ‘getDataDir’", err)
        cfg = (EV / "configure.stdout").read_text(encoding="utf-8")
        self.assertIn("Configuring executable 'alex' for alex-3.5.3.0", cfg)


if __name__ == "__main__":
    unittest.main()
